#include "dominoes/computer_player.hpp"
#include "dominoes/public_models.hpp"
#include "dominoes/greedy.hpp"

#include <algorithm>
#include <atomic>
#include <bit>
#include <cmath>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <iomanip>
#include <mutex>
#include <map>
#include <sstream>
#include <set>
#include <syncstream>
#include <thread>

namespace {

using namespace dominoes;
namespace fs = std::filesystem;
using Clock = std::chrono::steady_clock;
using public_models::Context;
using public_models::Event;
using public_models::HandRanker;
using public_models::PublicMoveScorer;
using public_models::event_features;
using public_models::features;

Seat other(Seat seat) { return seat == Seat::first ? Seat::second : Seat::first; }

void require(bool condition, const char* message) {
    if (!condition) throw std::runtime_error(message);
}

Action read_action(std::istream& input) {
    std::string name;
    input >> name;
    if (name == "draw") return Draw{};
    if (name == "pass") return Pass{};
    if (name == "highest-double") return PlayHighestDouble{};
    std::size_t tile;
    int direction;
    require(name == "move" && static_cast<bool>(input >> tile >> direction), "invalid fixture action");
    return Move{Domino::all().at(tile), static_cast<Direction>(direction)};
}

void verify(const HandRanker& ranker, const fs::path& path) {
    std::ifstream fixture(path);
    std::string trajectory;
    std::size_t record, event_count, hands;
    require(static_cast<bool>(std::getline(fixture, trajectory)) &&
            static_cast<bool>(fixture >> record >> event_count >> hands), "invalid verification fixture");
    std::ifstream moves(trajectory);
    std::string line;
    require(static_cast<bool>(std::getline(moves, line)), "missing fixture trajectory");
    std::istringstream header(line);
    std::string version, ending;
    unsigned seed;
    int target, first_score, second_score;
    require(static_cast<bool>(header >> version >> seed >> target >> ending >> first_score >> second_score) &&
            version == "self-play-v1" && (ending == "immediate" || ending == "finish-round"),
            "invalid fixture trajectory header");
    Game game(first_score, second_score, std::nullopt, target,
              ending == "finish-round" ? MatchEnd::finish_round : MatchEnd::immediate);
    std::array<std::vector<Event>, 2> history;
    for (std::size_t i = 1; i <= record; ++i) {
        require(static_cast<bool>(std::getline(moves,line)), "truncated fixture trajectory");
        std::istringstream input(line.substr(0, line.find('\t')));
        char type;
        require(static_cast<bool>(input >> type), "missing fixture record");
        if (type == 'D') {
            auto deal = Domino::all();
            for (auto& tile : deal) {
                std::size_t id;
                require(static_cast<bool>(input >> id), "truncated fixture deal");
                tile = Domino::all().at(id);
            }
            require(game.deal(deal), "invalid fixture deal");
            for (auto& events : history) events.clear();
            continue;
        }
        const auto action = read_action(input);
        const auto drawn = std::holds_alternative<Draw>(action)
            ? std::optional{game.boneyard().at(0)} : std::nullopt;
        const auto first = features(game, Seat::first);
        const auto second = features(game, Seat::second);
        const auto event = game.apply(action).value();
        if (game.phase() == Phase::playing) {
            history[0].push_back(event_features(first,event,Seat::first,drawn));
            history[1].push_back(event_features(second,event,Seat::second,drawn));
        }
    }
    const auto observer = game.active_seat().value();
    const auto context = features(game, observer);
    const auto& events = history[static_cast<std::size_t>(observer)];
    require(events.size() == event_count, "fixture history lengths differ");
    for (float actual : context) {
        float expected;
        require(static_cast<bool>(fixture >> expected) && std::abs(actual - expected) < 1e-6,
                "native context mismatch");
    }
    for (const auto& event : events) {
        for (float actual : event) {
            float expected;
            require(static_cast<bool>(fixture >> expected) && std::abs(actual - expected) < 1e-6,
                    "native event mismatch");
        }
    }
    const auto encoded = ranker.encode(context, events);
    float max_error = 0;
    for (std::size_t i = 0; i < hands; ++i) {
        TileMask hand;
        float expected;
        require(static_cast<bool>(fixture >> hand >> expected), "truncated fixture scores");
        max_error = std::max(max_error, std::abs(ranker.score(encoded, hand) - expected));
    }
    require(max_error < 2e-5, "native ranker scores differ from PyTorch");
    std::cout << "Verified " << hands << " ranks and " << event_count
              << " history events; max logit error " << max_error << '\n';
}

void play(unsigned seed, Seat gru, const NeuralSearch& model, const WinProbability& table,
          const HandRanker& early, const HandRanker& later, bool full_distribution,
          std::ostream* timing, bool all_placements, MatchEnd ending) {
    Game game(0, 0, std::nullopt, 250, ending);
    const unsigned first_seed = seed ^ 0x319a4c41U;
    const unsigned second_seed = seed ^ 0x6d65b133U;
    std::mt19937 deals(seed), first_random(first_seed), second_random(second_seed);
    ComputerPlayer first(game, first_random, first_seed, Strength::fast, model, table, nullptr, 1, Seat::first);
    ComputerPlayer second(game, second_random, second_seed, Strength::fast, model, table, nullptr, 1, Seat::second);
    const std::array players{&first, &second};
    const auto opponent = other(gru);
    std::vector<Event> history;
    int rounds = 0, opponent_plays = 0, early_turns = 0, later_turns = 0;
    bool opponent_drew = false, just_placed = false;
    const auto start = Clock::now();
    while (!game.winner()) {
        if (game.phase() == Phase::awaiting_deal) {
            auto tiles = Domino::all();
            std::shuffle(tiles.begin(), tiles.end(), deals);
            require(game.deal(tiles), "rejected paired deal");
            for (auto* player : players) player->start_round();
            history.clear();
            opponent_plays = 0;
            opponent_drew = just_placed = false;
            ++rounds;
        }
        Action action = PlayHighestDouble{};
        if (const auto seat = game.active_seat()) {
            auto& player = *players[static_cast<std::size_t>(*seat)];
            const auto moves = game.legal_moves();
            if (ending == MatchEnd::immediate) {
                for (const auto& move : moves) {
                    const int points = game.board().place(move.tile, move.direction)->score();
                    if (points % 5 == 0 && points + game.player(*seat).score >= 250) {
                        action = move;
                        break;
                    }
                }
            }
            if (!std::holds_alternative<Move>(action)) {
                const bool eligible = *seat == gru && just_placed && moves.size() > 1;
                const bool use_early = eligible && (all_placements || opponent_plays <= 2);
                const bool use_later = eligible && !all_placements && opponent_plays >= 3 && opponent_plays <= 4 && !opponent_drew;
                if (use_early || use_later) {
                    const auto& ranker = use_early ? early : later;
                    std::size_t hands = 0;
                    double scoring_seconds = 0;
                    const auto prepare_start = Clock::now();
                    player.prepare_learned_samples([&](std::span<SearchSample> samples) {
                        const auto score_start = Clock::now();
                        ranker.reweight(features(game, gru), history, samples);
                        scoring_seconds = std::chrono::duration<double>(Clock::now() - score_start).count();
                        hands = samples.size();
                        if (opponent_plays <= 2) ++early_turns;
                        else ++later_turns;
                    }, full_distribution, all_placements);
                    if (timing && hands) {
                        std::osyncstream(*timing) << seed << ',' << static_cast<int>(gru) << ','
                            << rounds << ',' << opponent_plays << ',' << hands << ',' << scoring_seconds
                            << ',' << std::chrono::duration<double>(Clock::now() - prepare_start).count()
                            << '\n' << std::flush_emit;
                    }
                } else if (player.needs_inference()) {
                    player.infer();
                }
                action = player.choose();
            }
        }
        std::array<std::optional<Game>, 2> before;
        for (std::size_t i = 0; i < players.size(); ++i) {
            if (players[i]->needs_position_before(action)) before[i] = game;
        }
        const auto current = features(game, gru);
        const auto drawn = std::holds_alternative<Draw>(action)
            ? std::optional{game.boneyard().at(0)} : std::nullopt;
        const auto event = game.apply(action).value();
        if (!event.round && !game.winner()) {
            for (std::size_t i = 0; i < players.size(); ++i) players[i]->observe(event, std::move(before[i]));
        }
        just_placed = event.actor == opponent && event.placement && std::holds_alternative<Move>(action);
        if (event.actor == opponent) {
            if (event.placement) ++opponent_plays;
            if (drawn) opponent_drew = true;
        }
        if (game.phase() == Phase::playing) history.push_back(event_features(current,event,gru,drawn));
    }
    std::osyncstream(std::cout) << seed << ',' << static_cast<int>(gru) << ','
        << static_cast<int>(*game.winner()) << ',' << game.player(Seat::first).score << ','
        << game.player(Seat::second).score << ',' << rounds << ',' << early_turns << ',' << later_turns
        << ',' << std::chrono::duration<double>(Clock::now() - start).count() << '\n' << std::flush_emit;
}

using PilotRecords = std::array<std::size_t, 8>;

template <class Visit>
void replay_pilot(const fs::path& path, Visit visit) {
    std::ifstream input(path);
    std::string version, ending, line;
    unsigned seed;
    int target, first_score, second_score;
    require(static_cast<bool>(input >> version >> seed >> target >> ending >> first_score >> second_score)
            && version == "self-play-v1" && target == 250 && ending == "immediate",
            "invalid pilot trajectory header");
    std::getline(input, line);
    Game game(first_score, second_score, std::nullopt, target, MatchEnd::immediate);
    std::size_t record = 0;
    while (std::getline(input, line)) {
        ++record;
        std::istringstream row(line.substr(0, line.find('\t')));
        char type;
        require(static_cast<bool>(row >> type), "missing pilot record type");
        if (type == 'D') {
            auto deal = Domino::all();
            for (auto& tile : deal) {
                std::size_t id;
                require(static_cast<bool>(row >> id), "truncated pilot deal");
                tile = Domino::all().at(id);
            }
            require(game.deal(deal), "invalid pilot deal");
            if (!visit(seed, record, game, nullptr, nullptr, std::nullopt)) return;
            continue;
        }
        require(type == 'A', "unknown pilot record type");
        const auto action = read_action(row);
        const Game before = game;
        const auto drawn = std::holds_alternative<Draw>(action)
            ? std::optional{game.boneyard().at(0)} : std::nullopt;
        const auto event = game.apply(action).value();
        if (!visit(seed, record, game, &before, &event, drawn)) return;
    }
    require(game.winner().has_value(), "incomplete pilot trajectory");
}

void verify_public_scorer(const PublicMoveScorer& scorer, const fs::path& games, const fs::path& cases) {
    std::ifstream input(cases);
    unsigned seed;
    std::size_t target_record;
    int count = 0;
    double maximum_error = 0;
    while (input >> seed >> target_record) {
        std::array<std::vector<Event>, 2> history;
        bool found = false;
        replay_pilot(games / (std::to_string(seed) + ".txt"),
                     [&](unsigned, std::size_t record, const Game& game, const Game* before,
                         const TurnResult* event, std::optional<Domino> drawn) {
            for (auto seat : {Seat::first, Seat::second}) {
                auto& events = history[static_cast<std::size_t>(seat)];
                if (!event) events.clear();
                else if (game.phase() == Phase::playing) {
                    events.push_back(event_features(features(*before, seat), *event, seat, drawn));
                }
            }
            if (record != target_record) return true;
            const auto seat = game.active_seat().value();
            std::size_t size;
            require(static_cast<bool>(input >> size) && size > 0, "invalid public scorer fixture");
            const auto actual = scorer.scores(game, seat, history[static_cast<std::size_t>(seat)], game.legal_actions());
            require(actual.size() == size, "public fixture action count differs");
            for (std::size_t i = 0; i < size; ++i) {
                std::size_t tile;
                int direction;
                double prediction;
                require(static_cast<bool>(input >> tile >> direction >> prediction), "truncated expected public score");
                const auto expected = Move{Domino::all().at(tile), static_cast<Direction>(direction)};
                const auto it = std::ranges::find_if(actual, [&](const ScoredAction& action) {
                    return std::get<Move>(action.action) == expected;
                });
                require(it != actual.end(), "public fixture move does not exist");
                maximum_error = std::max(maximum_error, std::abs(it->score - prediction));
                ++count;
            }
            found = true;
            return false;
        });
        require(found, "public scorer replay position missing");
    }
    require(input.eof() && count > 0 && maximum_error < 2e-5, "native public move scores differ from PyTorch");
    std::cout << "Verified " << count << " public scores; max error " << maximum_error << '\n';
}

enum class PruningPolicy { all_stages, openings, conservative_openings };

struct JellyfishMatch {
    const PublicMoveScorer* later_scorer;
    bool experimental;
};

void play_pruning(unsigned seed, Seat candidate, const NeuralSearch& model, const WinProbability& table,
                  const HandRanker& ranker, const PublicMoveScorer& scorer, std::ostream& timing, std::ostream* audit_log = nullptr, PruningPolicy policy = PruningPolicy::all_stages,
                  const JellyfishMatch* jellyfish_match = nullptr) {
    Game game(0, 0, std::nullopt, 250, MatchEnd::immediate);
    const unsigned first_seed = seed ^ 0x319a4c41U;
    const unsigned second_seed = seed ^ 0x6d65b133U;
    std::mt19937 deals(seed), first_random(first_seed), second_random(second_seed);
    ComputerPlayer first(game, first_random, first_seed, Strength::fast, model, table, nullptr, 1, Seat::first);
    ComputerPlayer second(game, second_random, second_seed, Strength::fast, model, table, nullptr, 1, Seat::second);
    const std::array players{&first, &second};
    std::array<std::vector<Event>, 2> history;
    std::optional<Seat> last_placement;
    int rounds = 0, initial_cuts = 0, later_cuts = 0, turn = 0;
    int jellyfish_scorer_moves = 0, gru_updates = 0;
    const auto jellyfish_seat = other(candidate);
    const bool greedy_opponent = jellyfish_match && !jellyfish_match->later_scorer;
    std::mt19937 greedy_random(candidate == Seat::first ? second_seed : first_seed);
    std::optional<Move> previous_move;
    const auto start = Clock::now();
    while (!game.winner()) {
        if (game.phase() == Phase::awaiting_deal) {
            auto tiles = Domino::all();
            std::shuffle(tiles.begin(), tiles.end(), deals);
            require(game.deal(tiles), "rejected paired deal");
            for (auto* player : players) player->start_round();
            for (auto& events : history) events.clear();
            last_placement.reset();
            previous_move.reset();
            ++rounds;
        }
        Action action = PlayHighestDouble{};
        if (const auto seat = game.active_seat()) {
            const auto i = static_cast<std::size_t>(*seat);
            auto& player = *players[i];
            const auto legal = game.legal_actions();
            if (greedy_opponent && *seat == jellyfish_seat) {
                action = choose_greedy_action(game, greedy_random).value();
            } else {
                for (const auto& possible : legal) {
                    const auto* move = std::get_if<Move>(&possible);
                    if (!move) continue;
                    const int points = game.board().place(move->tile, move->direction)->score();
                    if (points % 5 == 0 && points + game.player(*seat).score >= game.target_score()) {
                        action = possible;
                        break;
                    }
                }
                if (!std::holds_alternative<Move>(action)) {
                    std::optional<std::array<double, 3>> inference;
                    TileMask actual = 0;
                    TileMask most_likely = 0;
                    const auto tiles = game.board().size();
                    const bool jellyfish_scores = jellyfish_match && *seat == jellyfish_seat &&
                        tiles <= public_models::jellyfish_last_scored_board_size;
                    const bool may_use_gru = !jellyfish_match || (jellyfish_match->experimental && *seat == candidate);
                    if (jellyfish_scores) {
                        if (legal.size() == 1) {
                            action = legal.front();
                        } else {
                            const auto& public_scorer = tiles == 0 ? scorer : *jellyfish_match->later_scorer;
                            action = std::ranges::max(public_scorer.scores(game, *seat, history[i], legal),
                                                      {}, &ScoredAction::score).action;
                            ++jellyfish_scorer_moves;
                        }
                    } else {
                        if (may_use_gru && last_placement == other(*seat) && game.legal_moves().size() > 1) {
                            player.prepare_learned_samples([&](std::span<SearchSample> samples) {
                                ranker.reweight(features(game, *seat), history[i], samples);
                                ++gru_updates;
                                if (greedy_opponent) {
                                    for (auto tile : game.player(jellyfish_seat).hand) actual |= tile_bit(tile);
                                    double total = 0, actual_weight = 0, peak = 0;
                                    for (const auto& sample : samples) {
                                        TileMask mask = 0;
                                        for (auto tile : sample.opponent_hand) mask |= tile_bit(tile);
                                        total += sample.weight;
                                        if (mask == actual) actual_weight = sample.weight;
                                        if (sample.weight > peak) {
                                            peak = sample.weight;
                                            most_likely = mask;
                                        }
                                    }
                                    double bayes_total = 0, bayes_actual = 0;
                                    for (const auto& [mask, weight] : player.hand_weights()) {
                                        bayes_total += weight;
                                        if (mask == actual) bayes_actual = weight;
                                    }
                                    inference = std::array{1.0 / samples.size(), actual_weight / total,
                                        bayes_total > 0 ? bayes_actual / bayes_total : 0.0};
                                }
                            }, true, true);
                        } else if (player.needs_inference()) {
                            player.infer();
                        }
                    }
                    if (!jellyfish_scores && jellyfish_match) {
                        action = player.choose();
                    } else if (!jellyfish_match && tiles <= 6 && legal.size() > 2) {
                        const auto search_start = Clock::now();
                        std::vector<Action> roots;
                        std::optional<RootPruningCheckpoint> second_cut;
                        const bool conservative = policy == PruningPolicy::conservative_openings;
                        const bool near_target = game.player(Seat::first).score >= 200 ||
                                                 game.player(Seat::second).score >= 200;
                        const bool prune = policy == PruningPolicy::all_stages ||
                            (tiles == 0 && (!conservative || !near_target));
                        if (*seat == candidate && prune) {
                            const auto scores = scorer.scores(game, *seat, history[i], legal);
                            const double best = std::ranges::max(scores, {}, &ScoredAction::score).score;
                            const double margin = conservative ? 0.09 : (tiles == 0 ? 0.08 : 0.10);
                            for (const auto& score : scores) {
                                if (best - score.score <= margin) roots.push_back(score.action);
                            }
                            if (roots.size() < legal.size()) ++initial_cuts;
                            if (tiles > 0) second_cut = RootPruningCheckpoint{15, 0.06, 2};
                        }
                        TimedSearchResult search;
                        const auto audit = [&](std::span<const SearchSample> worlds, const TimedSearchResult& pruned) {
                            if (!audit_log || *seat != candidate || pruned.scores.empty() ||
                                pruned.scores.size() == legal.size()) return;
                            const auto chosen = std::get<Move>(
                                std::ranges::max_element(pruned.scores, {}, &ScoredAction::score)->action);
                            const auto reference = search_until(game, *seat, std::max(23, pruned.depth), worlds,
                                Clock::now() + std::chrono::seconds(8), 1, player.search_options());
                            if (reference.scores.empty()) return;
                            const auto predictions = scorer.scores(game, *seat, history[i], legal);
                            std::ostringstream hand;
                            for (auto tile : game.player(*seat).hand) hand << tile.id() << ' ';
                            std::osyncstream output(*audit_log);
                            for (std::size_t j = 0; j < legal.size(); ++j) {
                                const auto move = std::get<Move>(legal[j]);
                                const bool initially_kept = std::ranges::any_of(roots, [&](const Action& option) {
                                    return std::get<Move>(option) == move;
                                });
                                const bool finally_kept = std::ranges::any_of(pruned.scores, [&](const ScoredAction& option) {
                                    return std::get<Move>(option.action) == move;
                                });
                                output << seed << ',' << static_cast<int>(candidate) << ',' << rounds << ',' << turn
                                       << ',' << tiles << ',' << game.player(*seat).score << ','
                                       << game.player(other(*seat)).score << ',' << hand.str() << ','
                                       << move.tile.id() << ',' << static_cast<int>(move.direction) << ','
                                       << initially_kept << ',' << finally_kept << ',' << (chosen == move)
                                       << ',' << predictions[j].score << ',' << (1 + reference.scores[j].score) / 2
                                       << ',' << pruned.depth << ',' << reference.depth << ',' << worlds.size() << '\n';
                            }
                            output << std::flush_emit;
                        };
                        action = player.choose(roots, second_cut, &search, audit);
                        const auto initial_count = roots.empty() ? legal.size() : roots.size();
                        if (search.depth > 15 && search.scores.size() < initial_count) ++later_cuts;
                        std::osyncstream(timing) << seed << ',' << static_cast<int>(candidate) << ',' << rounds
                            << ',' << turn << ',' << (*seat == candidate) << ',' << tiles << ',' << legal.size()
                            << ',' << initial_count << ',' << search.scores.size() << ',' << search.depth
                            << ',' << std::chrono::duration<double>(Clock::now() - search_start).count()
                            << '\n' << std::flush_emit;
                    } else if (!jellyfish_scores) {
                        action = player.choose();
                    }
                    if (inference) {
                        const auto chosen = std::get<Move>(action);
                        const auto prior = previous_move.value();
                        std::osyncstream(timing)
                            << seed << ',' << static_cast<int>(candidate) << ',' << rounds << ',' << turn
                            << ',' << tiles << ',' << game.player(candidate).score << ',' << game.player(jellyfish_seat).score
                            << ',' << prior.tile.id() << ',' << static_cast<int>(prior.direction)
                            << ',' << chosen.tile.id() << ',' << static_cast<int>(chosen.direction)
                            << ',' << actual << ',' << most_likely
                            << ',' << (*inference)[0] << ',' << (*inference)[1] << ',' << (*inference)[2]
                            << '\n' << std::flush_emit;
                    }
                }
            }
        }
        std::array<std::optional<Game>, 2> before;
        std::array<Context, 2> current{features(game, Seat::first), features(game, Seat::second)};
        for (std::size_t i = 0; i < players.size(); ++i) {
            const bool track_choices = !jellyfish_match || static_cast<Seat>(i) != jellyfish_seat ||
                game.board().size() >= public_models::jellyfish_last_scored_board_size;
            if (track_choices && players[i]->needs_position_before(action)) before[i] = game;
        }
        const auto drawn = std::holds_alternative<Draw>(action)
            ? std::optional{game.boneyard().at(0)} : std::nullopt;
        const auto event = game.apply(action).value();
        last_placement = std::holds_alternative<Move>(action) ? event.actor : std::nullopt;
        previous_move = event.placement;
        ++turn;
        if (!event.round && !game.winner()) {
            for (std::size_t i = 0; i < players.size(); ++i) {
                players[i]->observe(event, std::move(before[i]));
                history[i].push_back(event_features(current[i], event, static_cast<Seat>(i), drawn));
            }
        }
    }
    std::osyncstream result(std::cout);
    result << seed << ',' << static_cast<int>(candidate) << ',' << static_cast<int>(*game.winner())
           << ',' << game.player(Seat::first).score << ',' << game.player(Seat::second).score << ',' << rounds;
    if (jellyfish_match) result << ',' << jellyfish_scorer_moves << ',' << gru_updates;
    else result << ',' << initial_cuts << ',' << later_cuts;
    result << ',' << std::chrono::duration<double>(Clock::now() - start).count() << '\n' << std::flush_emit;
}

void pruning_match(const fs::path& models, const fs::path& ranker_path, const fs::path& scorer_path,
                   int pairs, int workers, unsigned first_seed, const fs::path& timing_path, const fs::path& audit_path = {}, PruningPolicy policy = PruningPolicy::all_stages,
                   const fs::path& jellyfish_later_path = {}, bool experimental = false, bool greedy = false) {
    require(pairs > 0 && workers > 0, "pairs and workers must be positive");
    const NeuralSearch model{ValueOrder((models / "opening.weights").string().c_str()),
                             ValueOrder((models / "specialist.weights").string().c_str()),
                             ValueOrder((models / "late.weights").string().c_str())};
    const WinProbability table((models / "win-probability.txt").string().c_str(), MatchEnd::immediate);
    const HandRanker ranker(ranker_path);
    const PublicMoveScorer scorer(scorer_path);
    std::optional<PublicMoveScorer> later_scorer;
    std::optional<JellyfishMatch> jellyfish;
    if (!jellyfish_later_path.empty()) {
        later_scorer.emplace(jellyfish_later_path);
        jellyfish.emplace(JellyfishMatch{&*later_scorer, experimental});
    } else if (greedy) {
        jellyfish.emplace(JellyfishMatch{nullptr, experimental});
    }
    std::ofstream timing(timing_path), audit;
    require(timing.good(), "cannot open pruning timing output");
    if (!audit_path.empty()) {
        audit.open(audit_path);
        require(audit.good(), "cannot open pruning audit output");
        audit << "seed,pruning_seat,round,turn,tiles,own_score,other_score,own_hand,tile,direction,initial_kept,final_kept,chosen,public_probability,reference_probability,pruned_depth,reference_depth,worlds\n" << std::flush;
    }
    auto* audit_log = audit_path.empty() ? nullptr : &audit;
    if (greedy) {
        timing << "seed,bonefish_seat,round,turn,tiles,bonefish_score,greedy_score,greedy_tile,greedy_direction,bonefish_tile,bonefish_direction,actual_hand_mask,gru_top_hand_mask,uniform_probability,gru_actual_probability,bayes_actual_probability\n";
    } else {
    timing << "seed,pruning_seat,round,turn,pruning,tiles,legal,initial_candidates,final_candidates,depth,seconds\n";
    }
    timing << std::flush;
    const char* columns = jellyfish
        ? "seed,bonefish_seat,winner,first_final,second_final,rounds,jellyfish_scorer_moves,gru_updates,seconds"
        : "seed,pruning_seat,winner,first_final,second_final,rounds,initial_cuts,later_cuts,seconds";
    std::cout << columns << '\n' << std::flush;
    std::atomic<int> next{0};
    std::mutex mutex;
    std::exception_ptr failure;
    {
        std::vector<std::jthread> threads;
        for (int worker = 0; worker < std::min(workers, pairs); ++worker) {
            threads.emplace_back([&] {
                try {
                    for (int pair = next.fetch_add(1); pair < pairs; pair = next.fetch_add(1)) {
                        const auto seat = static_cast<Seat>(pair % 2);
                        play_pruning(first_seed + pair, seat, model, table, ranker, scorer, timing, audit_log, policy, jellyfish ? &*jellyfish : nullptr);
                        play_pruning(first_seed + pair, other(seat), model, table, ranker, scorer, timing, audit_log, policy, jellyfish ? &*jellyfish : nullptr);
                    }
                } catch (...) {
                    next.store(pairs);
                    std::lock_guard lock(mutex);
                    if (!failure) failure = std::current_exception();
                }
            });
        }
    }
    if (failure) std::rethrow_exception(failure);
}

void label_public_position(unsigned seed, std::size_t record, const Game& game,
                           const HandCandidates& belief, std::span<const Event> history, bool use_gru,
                           const HandRanker* ranker, const SettlementSearchOptions& options,
                           std::chrono::seconds budget, std::ostream& labels, bool reference, int depth_limit = 0) {
    const auto start = Clock::now();
    const auto seat = game.active_seat().value();
    const auto tiles = game.board().size();
    std::seed_seq salt{seed, static_cast<unsigned>(record), 0xf51dU};
    std::mt19937 random(salt);
    constexpr std::size_t breadth = 64;
    auto sampled = use_gru
        ? belief.sample_reweighted(game, breadth, random, [&](std::span<SearchSample> worlds) {
            ranker->reweight(features(game, seat), history, worlds);
        })
        : belief.sample_for_search(game, breadth, random, false);
    require(!sampled.worlds.empty(), "pilot position has no feasible worlds");
    std::vector<std::vector<SearchSample>> worlds;
    for (auto& sample : sampled.worlds) worlds.push_back({std::move(sample)});
    const auto prepared = Clock::now();
    const auto deadline = prepared + budget;
    const int settlement = settlement_depth(game);
    std::vector<int> depths{17, 19, 21, 23};
    if (reference) depths.insert(depths.end(), {25, 27});
    else if (tiles >= 4) depths.push_back(settlement);
    if (depth_limit) std::erase_if(depths, [depth_limit](int depth) { return depth > depth_limit; });
    int completed = 0;
    int attempted = 0;
    bool settled = false;
    for (const int target : depths) {
        attempted = std::min(target, settlement);
        const auto results = search_hands_at_depth(game, seat, attempted, worlds, deadline, 1, options);
        if (results.empty()) break;
        completed = attempted;
        settled = std::ranges::all_of(results, &TimedSearchResult::reached_round_end);
        const double elapsed = std::chrono::duration<double>(Clock::now() - prepared).count();
        std::osyncstream batch(labels);
        batch << std::setprecision(12);
        for (std::size_t i = 0; i < worlds.size(); ++i) {
            const auto& sample = worlds[i].front();
            TileMask mask = 0;
            for (auto tile : sample.opponent_hand) mask |= tile_bit(tile);
            std::ostringstream draws;
            for (auto tile : sample.draw_order) draws << tile.id() << ' ';
            for (const auto& scored : results[i].scores) {
                const auto& move = std::get<Move>(scored.action);
                batch << seed << ',' << record << ',' << tiles << ',' << completed << ',' << i << ','
                      << sample.weight << ',' << mask << ',' << draws.str() << ',' << move.tile.id()
                      << ',' << static_cast<int>(move.direction) << ',' << scored.score << ','
                      << results[i].reached_round_end << ',' << elapsed << '\n';
            }
        }
        batch << std::flush_emit;
        if (settled || attempted == settlement) break;
    }
    std::osyncstream(std::cout) << seed << ',' << record << ',' << tiles << ',' << use_gru << ','
        << belief.feasible_hand_count() << ',' << worlds.size() << ',' << completed << ',' << attempted
        << ',' << settled << ',' << (completed != attempted) << ','
        << std::chrono::duration<double>(prepared - start).count() << ','
        << std::chrono::duration<double>(Clock::now() - prepared).count() << '\n' << std::flush_emit;
}

void label_synthetic_openings(const fs::path& models, const fs::path& input_path,
                              const fs::path& output, int workers, std::chrono::seconds budget) {
    require(workers > 0 && budget.count() > 0, "invalid synthetic labeling limits");
    const NeuralSearch model{ValueOrder((models / "opening.weights").string().c_str()),
                             ValueOrder((models / "specialist.weights").string().c_str()),
                             ValueOrder((models / "late.weights").string().c_str())};
    const WinProbability table((models / "win-probability.txt").string().c_str(), MatchEnd::immediate);
    const auto phases = model.phases();
    auto options = model.options(phases);
    options.round_value = std::cref(table);
    struct Opening { unsigned id; int own; int opponent; TileMask mask; };
    std::vector<Opening> positions;
    std::ifstream input(input_path);
    for (Opening opening; input >> opening.id >> opening.own >> opening.opponent >> opening.mask;) {
        require(std::popcount(opening.mask) == 7 && opening.mask < (TileMask{1} << 28),
                "invalid synthetic opening hand");
        positions.push_back(opening);
    }
    require(input.eof() && !positions.empty(), "missing or invalid synthetic openings");
    fs::create_directories(output);
    require(!fs::exists(output / "labels.csv"), "synthetic label output already exists");
    std::ofstream labels(output / "labels.csv");
    labels.exceptions(std::ios::badbit | std::ios::failbit);
    labels << "seed,record,tiles,depth,world,weight,opponent_mask,draw_order,tile,direction,score,settled,elapsed_search_seconds\n" << std::flush;
    std::cout << "seed,record,tiles,gru,legal_hands,worlds,completed_depth,attempted_depth,settled,timeout,sample_seconds,search_seconds\n" << std::flush;
    std::atomic<std::size_t> next{0};
    std::mutex mutex;
    std::exception_ptr failure;
    {
        std::vector<std::jthread> threads;
        for (int worker = 0; worker < workers; ++worker) {
            threads.emplace_back([&] {
                try {
                    for (auto job = next.fetch_add(1); job < positions.size(); job = next.fetch_add(1)) {
                        const auto& opening = positions[job];
                        Game game(opening.own, opening.opponent, Seat::first, 250, MatchEnd::immediate);
                        auto deal = Domino::all();
                        std::stable_partition(deal.begin(), deal.end(), [&](Domino tile) {
                            return (opening.mask & tile_bit(tile)) != 0;
                        });
                        require(game.deal(deal), "invalid synthetic deal");
                        const HandCandidates belief(Seat::first, game.player(Seat::first).hand, 7);
                        label_public_position(opening.id, 1, game, belief, {}, false, nullptr, options,
                                              budget, labels, false);
                    }
                } catch (...) {
                    next.store(positions.size());
                    std::lock_guard lock(mutex);
                    if (!failure) failure = std::current_exception();
                }
            });
        }
    }
    if (failure) std::rethrow_exception(failure);
    labels.close();
}

void compare_root_bounds(const Game& game, const HandCandidates& belief, std::span<const Event> history,
                               unsigned seed, unsigned record, std::size_t index, const HandRanker* ranker,
                               const PublicMoveScorer& scorer, const SettlementSearchOptions& options,
                               std::chrono::seconds budget) {
    const auto seat = game.active_seat().value();
    std::seed_seq salt{seed, record, 0xf51dU};
    std::mt19937 random(salt);
    const auto setup = Clock::now();
    const auto sampled = ranker ? belief.sample_reweighted(game, 64, random, [&](std::span<SearchSample> worlds) {
        ranker->reweight(features(game, seat), history, worlds);
    }) : belief.sample_for_search(game, 64, random, false);
    const auto sampled_at = Clock::now();
    auto ordered = scorer.scores(game, seat, history, game.legal_actions());
    std::stable_sort(ordered.begin(), ordered.end(), [](const ScoredAction& a, const ScoredAction& b) {
        return a.score > b.score;
    });
    std::vector<Action> actions;
    for (const auto& move : ordered) actions.push_back(move.action);
    const double ordering_seconds = std::chrono::duration<double>(Clock::now() - sampled_at).count();
    const int depth = std::min(21, settlement_depth(game));
    std::array<RootBoundsResult, 2> results;
    std::array<double, 2> seconds;
    for (std::size_t arm = 0; arm < 2; ++arm) {
        const auto mode = (arm + index) % 2;
        const auto start = Clock::now();
        results[mode] = benchmark_root_bounds(game, seat, depth, sampled.worlds, actions,
                                              start + budget, options, mode == 1);
        seconds[mode] = std::chrono::duration<double>(Clock::now() - start).count();
    }
    const auto& [full, pruned] = results;
    bool agreed = false;
    if (!full.timed_out && !pruned.timed_out) {
        const auto best = std::ranges::max_element(full.scores, {}, &ScoredAction::score);
        const auto bounded = std::ranges::max_element(pruned.scores, {}, &ScoredAction::score);
        agreed = std::get<Move>(best->action) == std::get<Move>(bounded->action) &&
                 std::abs(best->score - bounded->score) < 1e-10;
        const auto expected = actions.size() * sampled.worlds.size();
        require(full.evaluations == expected && pruned.evaluations <= expected, "unexpected root work count");
    }
    std::osyncstream(std::cout) << seed << ',' << record << ',' << depth << ',' << actions.size() << ','
        << sampled.worlds.size() << ',' << std::chrono::duration<double>(sampled_at - setup).count()
        << ',' << ordering_seconds << ',' << seconds[0] << ',' << seconds[1] << ',' << full.evaluations
        << ',' << pruned.evaluations << ',' << pruned.pruned_moves << ',' << full.timed_out
        << ',' << pruned.timed_out << ',' << agreed << '\n' << std::flush_emit;
    require(full.timed_out || pruned.timed_out || agreed, "exact root pruning changed the result");
}

void compare_opening_root_bounds(const fs::path& models, const fs::path& weights, const fs::path& cases,
                                 int workers, std::chrono::seconds budget) {
    require(workers > 0 && budget.count() > 0, "invalid opening benchmark limits");
    const NeuralSearch model{ValueOrder((models / "opening.weights").string().c_str()),
                             ValueOrder((models / "specialist.weights").string().c_str()),
                             ValueOrder((models / "late.weights").string().c_str())};
    const WinProbability table((models / "win-probability.txt").string().c_str(), MatchEnd::immediate);
    const auto phases = model.phases();
    auto options = model.options(phases);
    options.round_value = std::cref(table);
    const PublicMoveScorer scorer(weights);
    struct Opening { unsigned seed; int own; int opponent; TileMask mask; };
    std::vector<Opening> positions;
    std::ifstream input(cases);
    for (Opening opening; input >> opening.seed >> opening.own >> opening.opponent >> opening.mask;) {
        require(std::popcount(opening.mask) == 7 && opening.mask < (TileMask{1} << 28),
                "invalid opening hand");
        positions.push_back(opening);
    }
    require(input.eof() && !positions.empty(), "missing or invalid opening cases");
    std::cout << "seed,record,depth,moves,worlds,sampling_seconds,ordering_seconds,full_seconds,pruned_seconds,full_evaluations,pruned_evaluations,pruned_moves,full_timeout,pruned_timeout,agreed\n" << std::flush;
    std::atomic<std::size_t> next{0};
    std::mutex mutex;
    std::exception_ptr failure;
    {
        std::vector<std::jthread> threads;
        for (int worker = 0; worker < workers; ++worker) {
            threads.emplace_back([&] {
                try {
                    for (auto i = next.fetch_add(1); i < positions.size(); i = next.fetch_add(1)) {
                        const auto& opening = positions[i];
                        auto deal = Domino::all();
                        std::stable_partition(deal.begin(), deal.end(), [&](Domino tile) {
                            return (opening.mask & tile_bit(tile)) != 0;
                        });
                        Game game(opening.own, opening.opponent, Seat::first, 250, MatchEnd::immediate);
                        require(game.deal(deal), "invalid opening deal");
                        const HandCandidates belief(Seat::first, game.player(Seat::first).hand, 7);
                        compare_root_bounds(game, belief, {}, opening.seed, 1, i, nullptr, scorer, options, budget);
                    }
                } catch (...) {
                    next.store(positions.size());
                    std::lock_guard lock(mutex);
                    if (!failure) failure = std::current_exception();
                }
            });
        }
    }
    if (failure) std::rethrow_exception(failure);
}

void label_opening_replies(const fs::path& models, const fs::path& weights, const fs::path& cases,
                           const fs::path& output, int workers, std::chrono::seconds budget,
                           const PublicMoveScorer* benchmark = nullptr, int depth_limit = 0) {
    require(workers > 0 && budget.count() > 0, "invalid reply labeling limits");
    const NeuralSearch model{ValueOrder((models / "opening.weights").string().c_str()),
                             ValueOrder((models / "specialist.weights").string().c_str()),
                             ValueOrder((models / "late.weights").string().c_str())};
    const WinProbability table((models / "win-probability.txt").string().c_str(), MatchEnd::immediate);
    const auto phases = model.phases();
    auto options = model.options(phases);
    options.round_value = std::cref(table);
    const HandRanker ranker(weights);
    struct Scenario {
        unsigned opening, record;
        int first_score, second_score;
        Move lead;
        std::array<Domino, Domino::tile_count> deal;
    };
    std::ifstream input(cases);
    require(input.good(), "missing opening reply cases");
    std::ofstream inventory(output / "scenarios.csv"), labels(output / "labels.csv");
    require(inventory.good() && labels.good(), "cannot write opening reply output");
    inventory << "opening,record,first_score,second_score,lead,draws,legal_replies,deal_order\n";
    labels << "seed,record,tiles,depth,world,weight,opponent_mask,draw_order,tile,direction,score,settled,elapsed_search_seconds\n" << std::flush;
    if (!benchmark) std::cout << "seed,record,tiles,gru,legal_hands,worlds,completed_depth,attempted_depth,settled,timeout,sample_seconds,search_seconds\n" << std::flush;
    if (benchmark) {
        std::cout << "seed,record,depth,moves,worlds,sampling_seconds,ordering_seconds,full_seconds,pruned_seconds,full_evaluations,pruned_evaluations,pruned_moves,full_timeout,pruned_timeout,agreed\n" << std::flush;
    }
    std::vector<Scenario> eligible;
    unsigned id;
    int first_score, second_score;
    TileMask mask;
    while (input >> id >> first_score >> second_score >> mask) {
        std::array<unsigned, 3> lead_ids;
        require(static_cast<bool>(input >> lead_ids[0] >> lead_ids[1] >> lead_ids[2]) &&
                std::popcount(mask) == 7 && lead_ids[0] != lead_ids[1] &&
                lead_ids[0] != lead_ids[2] && lead_ids[1] != lead_ids[2], "invalid reply opening");
        auto deal = Domino::all();
        std::stable_partition(deal.begin(), deal.end(), [&](Domino tile) { return mask & tile_bit(tile); });
        std::mt19937 random(id ^ 0x28c6d1e9U);
        for (unsigned sample = 0; sample < 5; ++sample) {
            std::shuffle(deal.begin() + 7, deal.end(), random);
            for (unsigned lead = 0; lead < lead_ids.size(); ++lead) {
                const Move move{Domino::all().at(lead_ids[lead]), Direction::left};
                Game game(first_score, second_score, Seat::first, 250, MatchEnd::immediate);
                require(game.deal(deal) && game.apply(move).has_value(), "invalid simulated opening");
                unsigned draws = 0;
                while (game.active_seat() == Seat::second) {
                    const auto legal = game.legal_actions();
                    if (legal.size() != 1 || !std::holds_alternative<Draw>(legal.front())) break;
                    game.apply(Draw{}).value();
                    ++draws;
                }
                const auto choices = game.active_seat() == Seat::second ? game.legal_moves().size() : 0;
                const unsigned record = sample * lead_ids.size() + lead + 1;
                inventory << id << ',' << record << ',' << first_score << ',' << second_score << ','
                          << move.tile.id() << ',' << draws << ',' << choices << ',';
                for (auto tile : deal) inventory << tile.id() << ' ';
                inventory << '\n';
                if (choices > 1) {
                    TileMask playable = 0;
                    for (const auto& reply : game.legal_moves()) playable |= tile_bit(reply.tile);
                    if (!benchmark || std::popcount(playable) > 1) {
                        eligible.push_back({id, record, first_score, second_score, move, deal});
                    }
                }
            }
        }
    }
    require(input.eof() && !eligible.empty(), "missing or malformed eligible reply cases");
    inventory.close();
    if (benchmark) {
        // Use one randomly chosen reply with distinct playable tiles per opening.
        std::mt19937 selection(917923);
        std::shuffle(eligible.begin(), eligible.end(), selection);
        std::set<unsigned> selected;
        std::erase_if(eligible, [&](const Scenario& scenario) {
            return !selected.insert(scenario.opening).second;
        });
    }
    std::atomic<std::size_t> next{0};
    std::mutex mutex;
    std::exception_ptr failure;
    {
        std::vector<std::jthread> threads;
        for (int worker = 0; worker < workers; ++worker) {
            threads.emplace_back([&] {
                try {
                    for (auto i = next.fetch_add(1); i < eligible.size(); i = next.fetch_add(1)) {
                        const auto& scenario = eligible[i];
                        constexpr auto responder = Seat::second;
                        Game game(scenario.first_score, scenario.second_score, Seat::first, 250, MatchEnd::immediate);
                        require(game.deal(scenario.deal), "invalid reply deal");
                        HandCandidates belief(responder, game.player(responder).hand, 7);
                        std::vector<Event> history;
                        const auto observe = [&](const Action& action, std::optional<Domino> drawn) {
                            const auto before = features(game, responder);
                            const auto event = game.apply(action).value();
                            belief.observe(game, event);
                            history.push_back(event_features(before, event, responder, drawn));
                        };
                        observe(scenario.lead, std::nullopt);
                        for (auto legal = game.legal_actions();
                             legal.size() == 1 && std::holds_alternative<Draw>(legal.front());
                             legal = game.legal_actions()) {
                            observe(Draw{}, game.boneyard().front());
                        }
                        require(game.active_seat() == responder && game.legal_moves().size() > 1,
                                "reply choice failed to replay");
                        if (benchmark) {
                            compare_root_bounds(game, belief, history, scenario.opening, scenario.record,
                                                i, &ranker, *benchmark, options, budget);
                        } else {
                            label_public_position(scenario.opening, scenario.record, game, belief, history,
                                                  true, &ranker, options, budget, labels, false, depth_limit);
                        }
                    }
                } catch (...) {
                    next.store(eligible.size());
                    std::lock_guard lock(mutex);
                    if (!failure) failure = std::current_exception();
                }
            });
        }
    }
    if (failure) std::rethrow_exception(failure);
    require(labels.good(), "failed to write reply labels");
}

void public_pilot(const fs::path& models, const fs::path& weights, const fs::path& games,
                  const fs::path& output, int quota, int workers, std::chrono::seconds budget, const fs::path& reference_file = {}, unsigned tile_mask = 255) {
    require((quota > 0 || !reference_file.empty()) && workers > 0 && budget.count() > 0, "pilot limits must be positive");
    const NeuralSearch model{ValueOrder((models / "opening.weights").string().c_str()),
                             ValueOrder((models / "specialist.weights").string().c_str()),
                             ValueOrder((models / "late.weights").string().c_str())};
    const WinProbability table((models / "win-probability.txt").string().c_str(), MatchEnd::immediate);
    const auto phases = model.phases();
    auto options = model.options(phases);
    options.round_value = std::cref(table);
    const HandRanker ranker(weights);

    std::vector<std::pair<fs::path, PilotRecords>> jobs;
    const bool reference = !reference_file.empty();
    if (reference) {
        std::ifstream input(reference_file);
        std::map<unsigned, PilotRecords> chosen;
        for (unsigned seed; input >> seed;) {
            std::size_t record;
            require(static_cast<bool>(input >> record) && record > 0 &&
                    chosen.try_emplace(seed, PilotRecords{record}).second, "invalid opening reference row");
        }
        require(input.eof() && !chosen.empty(), "missing or invalid opening reference list");
        for (const auto& [seed, records] : chosen) {
            jobs.emplace_back(games / (std::to_string(seed) + ".txt"), records);
        }
    } else {
        std::vector<fs::path> paths;
        for (const auto& entry : fs::directory_iterator(games)) {
            if (entry.is_regular_file() && entry.path().extension() == ".txt") paths.push_back(entry.path());
        }
        std::ranges::sort(paths);
        std::mt19937 selection(541907);
        std::shuffle(paths.begin(), paths.end(), selection);
        std::array<int, 8> selected{};
        for (std::size_t tiles = 0; tiles < selected.size(); ++tiles) {
            if ((tile_mask & (1U << tiles)) == 0) selected[tiles] = quota;
        }
        for (const auto& path : paths) {
            PilotRecords records{}, seen{};
            replay_pilot(path, [&](unsigned, std::size_t record, const Game& game,
                                 const Game*, const TurnResult*, std::optional<Domino>) {
                const auto tiles = game.board().size();
                if (tiles < selected.size() && selected[tiles] < quota &&
                    game.phase() == Phase::playing && game.legal_actions().size() > 1) {
                    if (std::uniform_int_distribution<std::size_t>(1, ++seen[tiles])(selection) == 1) {
                        records[tiles] = record;
                    }
                }
                return true;
            });
            if (std::ranges::any_of(records, [](auto record) { return record != 0; })) {
                jobs.emplace_back(path, records);
                for (std::size_t tiles = 0; tiles < records.size(); ++tiles) selected[tiles] += records[tiles] != 0;
            }
            if (std::ranges::all_of(selected, [quota](int count) { return count == quota; })) break;
        }
        require(std::ranges::all_of(selected, [quota](int count) { return count == quota; }),
                "insufficient recorded positions to fill the pilot quotas");
    }
    require(!fs::exists(output / "labels.csv"), "pilot output already exists");
    fs::create_directories(output);
    std::ofstream positions(output / "positions.csv"), labels(output / "labels.csv");
    positions.exceptions(std::ios::badbit | std::ios::failbit);
    labels.exceptions(std::ios::badbit | std::ios::failbit);
    positions << "seed,record,tiles\n";
    for (const auto& [path, records] : jobs) {
        for (std::size_t tiles = 0; tiles < records.size(); ++tiles) {
            if (records[tiles]) positions << path.stem().string() << ',' << records[tiles] << ',' << tiles << '\n';
        }
    }
    positions.close();
    labels << "seed,record,tiles,depth,world,weight,opponent_mask,draw_order,tile,direction,score,settled,elapsed_search_seconds\n" << std::flush;
    std::cout << "seed,record,tiles,gru,legal_hands,worlds,completed_depth,attempted_depth,settled,timeout,sample_seconds,search_seconds\n" << std::flush;
    std::atomic<std::size_t> next{0};
    std::mutex mutex;
    std::exception_ptr failure;
    {
        std::vector<std::jthread> threads;
        for (int worker = 0; worker < workers; ++worker) {
            threads.emplace_back([&] {
                try {
                    for (auto job = next.fetch_add(1); job < jobs.size(); job = next.fetch_add(1)) {
                        const auto& [path, records] = jobs[job];
                        const auto last = *std::ranges::max_element(records);
                        std::array<std::optional<HandCandidates>, 2> beliefs;
                        std::array<std::vector<Event>, 2> history;
                        std::array<bool, 2> evidence{};
                        std::size_t labeled = 0;
                        replay_pilot(path, [&](unsigned seed, std::size_t record, const Game& game,
                                              const Game* before, const TurnResult* event, std::optional<Domino> drawn) {
                            for (auto seat : {Seat::first, Seat::second}) {
                                const auto i = static_cast<std::size_t>(seat);
                                if (!event) {
                                    beliefs[i].emplace(seat, game.player(seat).hand, game.player(other(seat)).hand.size());
                                    history[i].clear();
                                    evidence[i] = false;
                                } else if (game.phase() == Phase::playing) {
                                    auto& belief = beliefs[i].value();
                                    belief.observe(game, *event);
                                    history[i].push_back(event_features(features(*before, seat), *event, seat, drawn));
                                    if (event->actor == other(seat) && std::holds_alternative<Move>(event->action)) {
                                        evidence[i] |= belief.placement_offers_choice(*before, std::get<Move>(event->action));
                                    }
                                }
                                const auto tiles = game.board().size();
                                if (tiles < records.size() && records[tiles] == record && game.active_seat() == seat) {
                                    require(game.phase() == Phase::playing && game.legal_moves().size() > 1,
                                            "reference record is not a multi-choice position");
                                    ++labeled;
                                    label_public_position(seed, record, game, beliefs[i].value(), history[i],
                                                          evidence[i], &ranker, options, budget, labels, reference);
                                }
                            }
                            return record < last;
                        });
                        require(labeled == static_cast<std::size_t>(std::ranges::count_if(records,
                                [](auto record) { return record != 0; })), "missing selected pilot position");
                    }
                } catch (...) {
                    next.store(jobs.size());
                    std::lock_guard lock(mutex);
                    if (!failure) failure = std::current_exception();
                }
            });
        }
    }
    if (failure) std::rethrow_exception(failure);
    labels.close();
}

void time_openings(const fs::path& models, const fs::path& games, const fs::path& cases,
                   std::chrono::seconds budget, std::size_t curve_workers, const fs::path& worlds_file = {}) {
    require(budget.count() > 0 && curve_workers > 0, "opening benchmark budget and workers must be positive");
    const NeuralSearch model{ValueOrder((models / "opening.weights").string().c_str()),
                             ValueOrder((models / "specialist.weights").string().c_str()),
                             ValueOrder((models / "late.weights").string().c_str())};
    const WinProbability table((models / "win-probability.txt").string().c_str(), MatchEnd::immediate);
    const auto phases = model.phases();
    auto options = model.options(phases);
    options.round_value = std::cref(table);
    std::map<std::pair<unsigned, std::size_t>, std::vector<SearchSample>> frozen;
    if (!worlds_file.empty()) {
        std::ifstream worlds(worlds_file);
        require(worlds.good(), "missing timing worlds");
        for (std::string line; std::getline(worlds, line);) {
            std::istringstream row(line);
            unsigned seed;
            std::size_t record;
            TileMask mask;
            SearchSample sample;
            require(static_cast<bool>(row >> seed >> record >> mask >> sample.weight), "invalid timing world");
            for (auto tile : Domino::all()) {
                if (mask & tile_bit(tile)) sample.opponent_hand.push_back(tile);
            }
            for (std::size_t id; row >> id;) sample.draw_order.push_back(Domino::all().at(id));
            require(row.eof(), "invalid timing draw order");
            frozen[{seed, record}].push_back(std::move(sample));
        }
    }
    std::ifstream input(cases);
    require(input.good(), "missing opening timing cases");
    std::cout << "seed,record,variant,candidates,depth,picked_tile,seconds,auditioned,promoted,audition_depth,score,direction,final_candidates\n" << std::flush;
    for (std::string line; std::getline(input, line);) {
        std::istringstream row(line);
        unsigned seed;
        std::size_t record;
        std::string variant;
        require(static_cast<bool>(row >> seed >> record >> variant), "invalid opening timing case");
        std::vector<Action> roots, fringe;
        auto* destination = &roots;
        for (std::string token; row >> token;) {
            if (token == "|") {
                destination = &fringe;
                continue;
            }
            const auto separator = token.find(':');
            const auto direction = separator == std::string::npos ? 0 : std::stoi(token.substr(separator + 1));
            require(direction >= 0 && direction < 4, "invalid timing direction");
            destination->emplace_back(Move{Domino::all().at(std::stoul(token)), static_cast<Direction>(direction)});
        }
        require(!roots.empty(), "missing opening timing candidates");
        bool found = false;
        replay_pilot(games / (std::to_string(seed) + ".txt"),
                     [&](unsigned, std::size_t index, const Game& game, const Game*,
                         const TurnResult*, std::optional<Domino>) {
            if (index != record) return true;
            require(game.phase() == Phase::playing && (!worlds_file.empty() || game.board().size() == 0),
                    "invalid timing position");
            const auto seat = game.active_seat().value();
            const HandCandidates belief(seat, game.player(seat).hand, game.player(other(seat)).hand.size());
            std::seed_seq salt{seed, static_cast<unsigned>(record), 0xf51dU};
            std::mt19937 random(salt);
            const auto worlds = worlds_file.empty()
                ? belief.sample_for_search(game, 64, random, false).worlds : frozen.at({seed, record});
            const auto start = Clock::now();
            const auto print_direction = [](const auto& move) { return static_cast<int>(move.direction); };
            if (variant == "curve") {
                const auto emit = [&](const TimedSearchResult& result) {
                    if (result.depth < 9) return;
                    const double elapsed = std::chrono::duration<double>(Clock::now() - start).count();
                    for (const auto& action : result.scores) {
                        std::cout << seed << ',' << record << ',' << variant << ',' << roots.size() << ','
                                  << result.depth << ',' << std::get<Move>(action.action).tile.id() << ','
                                  << elapsed << ",0,0,0," << std::setprecision(12) << action.score
                                  << ',' << print_direction(std::get<Move>(action.action)) << ',' << result.scores.size() << '\n' << std::flush;
                    }
                };
                const auto result = search_until(game, seat, 25, worlds,
                                                 start + budget, curve_workers, options, emit, roots);
                if (!result.timed_out) emit(result);
                found = true;
                return false;
            }
            int audition_depth = 0;
            std::size_t promoted = 0;
            if (!fringe.empty()) {
                auto audition = roots;
                audition.insert(audition.end(), fringe.begin(), fringe.end());
                const auto shallow = search_until(game, seat, 9, worlds,
                                                  start + budget / 5, 1, options, {}, audition);
                audition_depth = shallow.depth;
                if (audition_depth >= 5) {
                    const double best_score = std::ranges::max(shallow.scores, {}, &ScoredAction::score).score;
                    constexpr double promotion_gap = 0.06;  // Three win-probability points.
                    for (std::size_t i = roots.size(); i < audition.size(); ++i) {
                        if (shallow.scores[i].score >= best_score - promotion_gap) {
                            roots.push_back(audition[i]);
                            ++promoted;
                        }
                    }
                }
            }
            const auto checkpoint = variant == "cut10-late"
                ? std::optional{RootPruningCheckpoint{15, 0.06, 2}} : std::nullopt;
            const auto result = search_until(game, seat, settlement_depth(game), worlds,
                                             start + budget, 1, options, {}, roots, checkpoint);
            const auto best = std::ranges::max_element(result.scores, {}, &ScoredAction::score);
            const int picked = best == result.scores.end() ? -1 : std::get<Move>(best->action).tile.id();
            std::cout << seed << ',' << record << ',' << variant << ',' << roots.size() << ',' << result.depth
                      << ',' << picked << ',' << std::chrono::duration<double>(Clock::now() - start).count()
                      << ',' << fringe.size() << ',' << promoted << ',' << audition_depth << ",," << (best == result.scores.end() ? -1 : print_direction(std::get<Move>(best->action))) << ',' << result.scores.size() << '\n' << std::flush;
            found = true;
            return false;
        });
        require(found, "timing replay did not reach the selected opening");
    }
}

}  // namespace

int main(int argc, char** argv) try {
    if (argc == 9 && std::string_view(argv[1]) == "greedy-match") {
        pruning_match(argv[2], argv[3], argv[4], std::stoi(argv[5]), std::stoi(argv[6]),
                      std::stoul(argv[7]), argv[8], {}, PruningPolicy::all_stages, {}, true, true);
        return 0;
    }
    if (argc == 11 && std::string_view(argv[1]) == "jellyfish-match") {
        const std::string_view version = argv[10];
        require(version == "bayes" || version == "gru", "expected bayes or gru");
        pruning_match(argv[2], argv[3], argv[4], std::stoi(argv[6]), std::stoi(argv[7]),
                      std::stoul(argv[8]), argv[9], {}, PruningPolicy::all_stages, argv[5], version == "gru");
        return 0;
    }
    if (argc == 7 && std::string_view(argv[1]) == "opening-root-bounds") {
        compare_opening_root_bounds(argv[2], argv[3], argv[4], std::stoi(argv[5]),
                                    std::chrono::seconds(std::stoi(argv[6])));
        return 0;
    }
    if (argc == 9 && std::string_view(argv[1]) == "reply-root-bounds") {
        const PublicMoveScorer scorer(argv[4]);
        label_opening_replies(argv[2], argv[3], argv[5], argv[6], std::stoi(argv[7]),
                              std::chrono::seconds(std::stoi(argv[8])), &scorer);
        return 0;
    }
    if ((argc == 8 || argc == 9) && std::string_view(argv[1]) == "opening-replies") {
        const int depth = argc == 9 ? std::stoi(argv[8]) : 23;
        require(depth == 17 || depth == 19 || depth == 21 || depth == 23, "unsupported reply depth");
        label_opening_replies(argv[2], argv[3], argv[4], argv[5], std::stoi(argv[6]),
                              std::chrono::seconds(std::stoi(argv[7])), nullptr, depth);
        return 0;
    }
    if (argc == 7 && std::string_view(argv[1]) == "synthetic-openings") {
        label_synthetic_openings(argv[2], argv[3], argv[4], std::stoi(argv[5]),
                                 std::chrono::seconds(std::stoi(argv[6])));
        return 0;
    }
    if (argc == 9) {
        const std::string_view mode = argv[1];
        if (mode == "opening-pruning-match" || mode == "conservative-opening-match") {
            const auto policy = mode == "opening-pruning-match"
                ? PruningPolicy::openings : PruningPolicy::conservative_openings;
            pruning_match(argv[2], argv[3], argv[4], std::stoi(argv[5]), std::stoi(argv[6]),
                          std::stoul(argv[7]), argv[8], {}, policy);
            return 0;
        }
    }
    if ((argc == 9 || argc == 10) && std::string_view(argv[1]) == "pruning-match") {
        pruning_match(argv[2], argv[3], argv[4], std::stoi(argv[5]), std::stoi(argv[6]),
                      std::stoul(argv[7]), argv[8], argc == 10 ? fs::path(argv[9]) : fs::path{});
        return 0;
    }
    if (argc == 5 && std::string_view(argv[1]) == "verify-public-scorer") {
        verify_public_scorer(PublicMoveScorer(argv[2]), argv[3], argv[4]);
        return 0;
    }

    if (argc == 7 && std::string_view(argv[1]) == "time-positions") {
        time_openings(argv[2], argv[3], argv[4], std::chrono::seconds(std::stoi(argv[5])), 1, argv[6]);
        return 0;
    }
    if ((argc == 6 || argc == 7) && std::string_view(argv[1]) == "time-openings") {
        time_openings(argv[2], argv[3], argv[4], std::chrono::seconds(std::stoi(argv[5])),
                      argc == 7 ? std::stoul(argv[6]) : 1);
        return 0;
    }
    if (argc == 9 && std::string_view(argv[1]) == "public-pilot") {
        public_pilot(argv[2], argv[3], argv[4], argv[5], std::stoi(argv[6]), std::stoi(argv[7]),
                     std::chrono::seconds(std::stoi(argv[8])));
        return 0;
    }
    if (argc == 10 && std::string_view(argv[1]) == "public-volume") {
        unsigned mask = 0;
        for (const char tile : std::string_view(argv[9])) {
            require(tile >= '0' && tile <= '7', "invalid public-volume tile count");
            mask |= 1U << (tile - '0');
        }
        require(mask != 0, "public-volume requires at least one tile count");
        public_pilot(argv[2], argv[3], argv[4], argv[5], std::stoi(argv[6]), std::stoi(argv[7]),
                     std::chrono::seconds(std::stoi(argv[8])), {}, mask);
        return 0;
    }
    if (argc == 9 && std::string_view(argv[1]) == "public-reference") {
        public_pilot(argv[2], argv[3], argv[4], argv[5], 0, std::stoi(argv[7]),
                     std::chrono::seconds(std::stoi(argv[8])), argv[6]);
        return 0;
    }
    if (argc == 4 && std::string_view(argv[1]) == "verify") {
        verify(HandRanker(argv[2]), argv[3]);
        return 0;
    }
    const bool finish_round = argc == 10 && std::string_view(argv[9]) == "finish-round";
    if (argc != 7 && argc != 9 && !finish_round) {
        std::cerr << "Usage: dominoes_inference_match MODEL_DIR EARLY_WEIGHTS LATER_WEIGHTS PAIRS WORKERS FIRST_SEED | PAIRS WORKERS SEED_FILE [--full-distribution|--all-placements] TIMING_CSV [finish-round]\n";
        std::cerr << "       dominoes_inference_match public-pilot MODEL_DIR GRU_WEIGHTS GAMES_DIR OUTPUT POSITIONS_PER_COUNT WORKERS SECONDS_PER_POSITION\n";
        return 1;
    }
    const auto ending = finish_round ? MatchEnd::finish_round : MatchEnd::immediate;
    const fs::path dir = argv[1];
    const NeuralSearch model{ValueOrder((dir / "opening.weights").string().c_str()),
                             ValueOrder((dir / "specialist.weights").string().c_str()),
                             ValueOrder((dir / "late.weights").string().c_str())};
    const WinProbability table((dir / "win-probability.txt").string().c_str(), ending);
    const HandRanker early(argv[2]), later(argv[3]);
    const int pairs = std::stoi(argv[4]);
    const int workers = std::stoi(argv[5]);
    require(pairs > 0 && workers > 0, "pairs and workers must be positive");
    const bool full_distribution = argc >= 9;
    const bool all_placements = full_distribution && std::string_view(argv[7]) == "--all-placements";
    std::vector<unsigned> seeds;
    std::ofstream timing;
    if (full_distribution) {
        require(all_placements || std::string_view(argv[7]) == "--full-distribution", "unknown sampling mode");
        std::ifstream input(argv[6]);
        for (unsigned seed; input >> seed;) seeds.push_back(seed);
        require(input.eof() && seeds.size() == static_cast<std::size_t>(pairs), "invalid seed file");
        timing.exceptions(std::ios::badbit | std::ios::failbit);
        timing.open(argv[8]);
        timing << "seed,gru_seat,round,opponent_play,hands_scored,scoring_seconds,prepare_seconds\n" << std::flush;
    } else {
        const unsigned first_seed = std::stoul(argv[6]);
        for (int i = 0; i < pairs; ++i) seeds.push_back(first_seed + i);
    }
    std::cout << "seed,gru_seat,winner,first_final,second_final,rounds,early_gru_turns,later_gru_turns,seconds\n"
              << std::flush;
    std::atomic<int> next{0};
    std::mutex mutex;
    std::exception_ptr failure;
    {
        std::vector<std::jthread> threads;
        for (int i = 0; i < std::min(workers, pairs); ++i) {
            threads.emplace_back([&] {
                try {
                    for (int pair = next.fetch_add(1); pair < pairs; pair = next.fetch_add(1)) {
                        const auto seat = static_cast<Seat>(pair % 2);
                        play(seeds[pair], seat, model, table, early, later, full_distribution, full_distribution ? &timing : nullptr, all_placements, ending);
                        play(seeds[pair], other(seat), model, table, early, later, full_distribution, full_distribution ? &timing : nullptr, all_placements, ending);
                    }
                } catch (...) {
                    next.store(pairs);
                    std::lock_guard lock(mutex);
                    if (!failure) failure = std::current_exception();
                }
            });
        }
    }
    if (failure) std::rethrow_exception(failure);
    return 0;
} catch (const std::exception& error) {
    std::cerr << error.what() << '\n';
    return 1;
}
