#include "dominoes/greedy.hpp"
#include "dominoes/computer_player.hpp"
#include "dominoes/hand_candidates.hpp"
#include "dominoes/neural_search.hpp"
#include "dominoes/public_models.hpp"
#include "dominoes/win_probability.hpp"

#include <algorithm>
#include <atomic>
#include <mutex>
#include <syncstream>
#include <thread>
#include <filesystem>
#include <fstream>
#include <iomanip>
#include <iostream>
#include <map>
#include <numeric>
#include <sstream>

namespace {

using namespace dominoes;
using Clock = std::chrono::steady_clock;
namespace fs = std::filesystem;

struct Opening {
    std::string name;
    int own_score;
    int opponent_score;
    std::array<Domino, 7> hand;
    Move opening;
    Move fixed_reply;
};

std::string describe(Domino tile) {
    return std::to_string(tile.high()) + "-" + std::to_string(tile.low());
}

std::string describe(const Action& action) {
    if (const auto* move = std::get_if<Move>(&action)) {
        return describe(move->tile) + ":" + std::to_string(static_cast<int>(move->direction));
    }
    return std::holds_alternative<Pass>(action) ? "pass" : "draw";
}

struct Group {
    Game position;
    std::vector<std::vector<SearchSample>> worlds;
};

void add_world(std::map<std::string, Group>& groups, std::string observation, const Game& state, double weight, Seat opener) {
    auto& group = groups.try_emplace(std::move(observation), Group{state, {}}).first->second;
    if (group.position.player(opener).hand != state.player(opener).hand ||
        group.position.legal_actions().size() != state.legal_actions().size()) {
        throw std::logic_error("observable group merged different choices");
    }
    group.worlds.push_back({{state.player(public_models::other(opener)).hand, state.boneyard(), weight}});
}

struct Followups {
    std::map<std::string, Group> groups;
    double total = 0;
    double common_value = 0;
};

// At a free opening, the reply player knows the opening tile and their own
// tiles. Sampling uniformly from the rest avoids enumerating every legal hand.
std::vector<SearchSample> opening_reply_worlds(const Game& state, std::mt19937& random, Seat opener) {
    TileMask known = 0;
    for (auto tile : state.player(public_models::other(opener)).hand) known |= tile_bit(tile);
    std::vector<Domino> unseen;
    for (auto tile : Domino::all()) {
        if (!(known & tile_bit(tile)) && !state.board().contains(tile)) unseen.push_back(tile);
    }
    const auto hand_size = state.player(opener).hand.size();
    std::vector<SearchSample> worlds;
    for (int i = 0; i < 8; ++i) {
        std::shuffle(unseen.begin(), unseen.end(), random);
        worlds.push_back({{unseen.begin(), unseen.begin() + hand_size},
                          {unseen.begin() + hand_size, unseen.end()}, 1});
    }
    return worlds;
}

Followups collect_followups(const Game& position,
                           std::span<const SearchSample> samples, Move move, unsigned seed,
                           const SettlementSearchOptions& options, std::optional<Move> fixed_reply, bool searched_reply,
                           Clock::time_point deadline, bool direct_reply_samples = false,
                           const public_models::PublicMoveScorer* scorer = nullptr, Seat opener = Seat::first) {
    Followups followups;
    for (std::size_t world = 0; world < samples.size(); ++world) {
        if (Clock::now() >= deadline) return {};
        const auto& sample = samples[world];
        auto state = position.with_hidden_tiles(opener, sample.opponent_hand, sample.draw_order).value();
        const auto before_opening = scorer ? public_models::features(state, public_models::other(opener)) : public_models::Context{};
        auto result = state.apply(move).value();
        std::mt19937 reply_random(seed ^ static_cast<unsigned>(world * 0x9e3779b9U));
        std::string observation;
        if (fixed_reply) {
            const auto replies = state.legal_actions();
            if (!std::ranges::any_of(replies, [&](const Action& action) {
                const auto* reply = std::get_if<Move>(&action);
                return reply && *reply == *fixed_reply;
            })) continue;
            result = state.apply(*fixed_reply).value();
            observation = describe(*fixed_reply);
        } else {
            std::optional<HandCandidates> reply_belief;
            if (searched_reply && !direct_reply_samples && state.active_seat() == public_models::other(opener)) {
                reply_belief.emplace(public_models::other(opener), sample.opponent_hand, position.player(opener).hand.size());
                reply_belief->observe(state, result);
            }
            std::vector<public_models::Event> history;
            if (scorer) history.push_back(public_models::event_features(before_opening, result, public_models::other(opener), std::nullopt));
            while (state.active_seat() == public_models::other(opener)) {
                auto reply = choose_greedy_action(state, reply_random).value();
                const auto legal = state.legal_actions();
                if (scorer && legal.size() > 1) {
                    reply = std::ranges::max(scorer->scores(state, public_models::other(opener), history, legal),
                                             {}, &ScoredAction::score).action;
                } else if (searched_reply && legal.size() > 1) {
                    TileMask own = 0;
                    for (auto tile : state.player(public_models::other(opener)).hand) own |= tile_bit(tile);
                    std::seed_seq reply_seed{seed, static_cast<unsigned>(own), static_cast<unsigned>(move.tile.id())};
                    std::mt19937 sample_random(reply_seed);
                    auto reply_worlds = direct_reply_samples ? opening_reply_worlds(state, sample_random, opener)
                        : reply_belief->sample_for_search(state, 8, sample_random, false).worlds;
                    const auto predicted = score_sampled_actions(state, public_models::other(opener), 5, reply_worlds, 1, options);
                    reply = std::ranges::max(predicted, {}, &ScoredAction::score).action;
                }
                observation += describe(reply) + "/";
                if (scorer && std::holds_alternative<Draw>(reply)) {
                    const auto drawn = state.boneyard().front();
                    const auto before_draw = public_models::features(state, public_models::other(opener));
                    result = state.apply(reply).value();
                    history.push_back(public_models::event_features(before_draw, result, public_models::other(opener), drawn));
                } else {
                    result = state.apply(reply).value();
                }
                if (reply_belief && state.phase() == Phase::playing) reply_belief->observe(state, result);
            }
        }
        // Our own draws reveal a tile. Opponent draws above only reveal the action.
        while (state.active_seat() == opener) {
            const auto choices = state.legal_actions();
            if (choices.size() != 1 || !std::holds_alternative<Draw>(choices.front())) break;
            observation += "own-" + describe(state.boneyard().front()) + "/";
            result = state.apply(Draw{}).value();
        }
        followups.total += sample.weight;
        if (state.winner()) {
            followups.common_value += sample.weight * (*state.winner() == opener ? 1 : -1);
        } else if (result.round) {
            followups.common_value += sample.weight * options.round_value(state, opener, *result.round);
        } else {
            add_world(followups.groups, std::move(observation), state, sample.weight, opener);
        }
    }
    return followups;
}

struct FollowupScores {
    double shared;
    double fused;
    double uncertain_weight = 0;
    std::size_t multi_world_groups = 0;
    std::size_t single_world_groups = 0;
};

std::optional<FollowupScores> score_followups(const Followups& followups, int depth, std::size_t workers,
                                             const SettlementSearchOptions& options, Clock::time_point deadline,
                                             std::ostream* details = nullptr, Seat opener = Seat::first) {
    FollowupScores summary{followups.common_value, followups.common_value};
    for (const auto& [observation, group] : followups.groups) {
        const auto results = search_hands_at_depth(group.position, opener, depth,
                                                  group.worlds, deadline, workers, options);
        if (results.empty()) return std::nullopt;
        std::vector<double> values(results.front().scores.size());
        double group_weight = 0, group_fused = 0;
        for (std::size_t i = 0; i < results.size(); ++i) {
            const auto weight = group.worlds[i].front().weight;
            group_weight += weight;
            const auto& scores = results[i].scores;
            for (std::size_t j = 0; j < scores.size(); ++j) values[j] += weight * scores[j].score;
            group_fused += weight * std::ranges::max(scores, {}, &ScoredAction::score).score;
        }
        const double group_shared = std::ranges::max(values);
        summary.fused += group_fused;
        summary.shared += group_shared;
        if (results.size() > 1 && values.size() > 1) {
            ++summary.multi_world_groups;
            summary.uncertain_weight += group_weight;
        }
        if (results.size() == 1) ++summary.single_world_groups;
        if (details) {
            for (std::size_t j = 0; j < values.size(); ++j) {
                *details << observation << ',' << results.size() << ',' << describe(results.front().scores[j].action)
                          << ',' << 50 * (1 + values[j] / group_weight) << ','
                          << 50 * (group_fused - group_shared) / group_weight << '\n';
            }
        }
    }
    return summary;
}

void evaluate(const Opening& opening, const Game& position, std::span<const SearchSample> samples,
              Move move, unsigned seed, int depth, std::size_t workers, const SettlementSearchOptions& options,
              bool fixed_reply, bool searched_reply, std::chrono::seconds budget) {
    const auto start = Clock::now();
    const auto deadline = start + budget;
    const auto followups = collect_followups(position, samples, move, seed, options,
                                             fixed_reply ? std::optional{opening.fixed_reply} : std::nullopt,
                                             searched_reply, deadline);
    if (followups.total == 0) return;
    std::ostringstream details;
    const auto scores = score_followups(followups, depth, workers, options, deadline,
                                        fixed_reply ? &details : nullptr);
    if (!scores) {
        std::cerr << "timeout," << opening.name << ',' << seed << ',' << depth << ','
                  << describe(move.tile) << ',' << budget.count() << '\n';
        return;
    }
    std::istringstream detail_rows(details.str());
    for (std::string line; std::getline(detail_rows, line);) {
        std::cerr << opening.name << ',' << seed << ',' << depth << ',' << describe(move.tile) << ',' << line << '\n';
    }
    const auto total = followups.total;
    std::cout << opening.name << ',' << seed << ',' << depth << ',' << (fixed_reply ? "fixed" : searched_reply ? "search5x8" : "greedy")
              << ',' << describe(move.tile) << ',' << total << ',' << followups.groups.size() << ',' << scores->single_world_groups
              << ',' << scores->multi_world_groups << ',' << scores->uncertain_weight / total << ','
              << 50 * (1 + scores->fused / total) << ',' << 50 * (1 + scores->shared / total) << ','
              << 50 * (scores->fused - scores->shared) / total
              << ',' << std::chrono::duration<double>(Clock::now() - start).count() << '\n' << std::flush;
}

struct SharedOpening {
    int depth;
    std::optional<Action> chosen, independent;
    double prep_seconds, choice_weight;
};

SharedOpening search_shared_opening(const Game& position,
        std::span<const SearchSample> samples, unsigned seed, std::size_t workers,
        const SettlementSearchOptions& options, Clock::time_point deadline,
        const public_models::PublicMoveScorer* scorer, Seat opener) {
    const auto start = Clock::now();
    const auto actions = position.legal_actions();
    std::vector<Followups> positions;
    for (const auto& action : actions) {
        auto followups = collect_followups(position, samples, std::get<Move>(action),
                                           seed, options, std::nullopt, !scorer, deadline, true, scorer, opener);
        if (followups.total == 0) break;
        positions.push_back(std::move(followups));
    }
    const double prep_seconds = std::chrono::duration<double>(Clock::now() - start).count();
    int completed = 0;
    std::optional<Action> chosen, independent;
    double choice_weight = 0;
    if (positions.size() == actions.size()) {
        // Opening and reply precede the first follow-up. Forced draws are grouped as observations.
        for (int depth = 1; depth + 2 <= settlement_depth(position); depth += 2) {
            std::vector<FollowupScores> pass;
            for (const auto& followups : positions) {
                if (Clock::now() >= deadline) break;
                auto value = score_followups(followups, depth, workers, options, deadline, nullptr, opener);
                if (!value) break;
                pass.push_back(*value);
            }
            if (pass.size() != actions.size() || Clock::now() >= deadline) break;
            completed = depth + 2;
            std::size_t best = 0, fused = 0;
            for (std::size_t i = 1; i < pass.size(); ++i) {
                if (pass[i].shared > pass[best].shared) best = i;
                if (pass[i].fused > pass[fused].fused) fused = i;
            }
            chosen = actions[best];
            independent = actions[fused];
            choice_weight = pass[best].uncertain_weight / positions[best].total;
        }
    }
    return {completed, chosen, independent, prep_seconds, choice_weight};
}

void time_opening(const Opening& opening, const Game& position, std::span<const SearchSample> samples,
                  unsigned seed, std::size_t workers, const SettlementSearchOptions& options,
                  std::chrono::seconds budget, bool shared_first,
                  const public_models::PublicMoveScorer* jellyfish) {
    const auto ordinary = [&] {
        const auto start = Clock::now();
        const auto result = search_until(position, Seat::first, settlement_depth(position), samples,
                                         start + budget, workers, options);
        const auto best = std::ranges::max_element(result.scores, {}, &ScoredAction::score);
        std::cout << opening.name << ",fast," << result.depth << ','
                  << (best == result.scores.end() ? "-" : describe(best->action)) << ",0,"
                  << std::chrono::duration<double>(Clock::now() - start).count() << ",0,-\n" << std::flush;
    };

    const auto shared = [&](const public_models::PublicMoveScorer* scorer) {
        const auto start = Clock::now();
        const auto result = search_shared_opening(position, samples, seed, workers, options,
                                                  start + budget, scorer, Seat::first);
        std::cout << opening.name << (scorer ? ",jellyfish," : ",shared,") << result.depth << ','
                  << (result.chosen ? describe(*result.chosen) : "-") << ',' << result.prep_seconds << ','
                  << std::chrono::duration<double>(Clock::now() - start).count() << ','
                  << result.choice_weight << ',' << (result.independent ? describe(*result.independent) : "-")
                  << '\n' << std::flush;
    };
    const auto comparison = [&] {
        if (jellyfish) shared(jellyfish);
        else ordinary();
    };
    if (shared_first) { shared(nullptr); comparison(); }
    else { comparison(); shared(nullptr); }
}

void play_pair_game(unsigned seed, Seat shared, const NeuralSearch& model, const WinProbability& table,
                    std::ostream& timings, const public_models::PublicMoveScorer* jellyfish) {
    Game game(0, 0, std::nullopt, 250, MatchEnd::immediate);
    const std::array<unsigned, 2> seeds{seed ^ 0x319a4c41U, seed ^ 0x6d65b133U};
    std::mt19937 deals(seed), first_random(seeds[0]), second_random(seeds[1]);
    ComputerPlayer first(game, first_random, seeds[0], Strength::fast, model, table, nullptr, 1, Seat::first);
    ComputerPlayer second(game, second_random, seeds[1], Strength::fast, model, table, nullptr, 1, Seat::second);
    const std::array players{&first, &second};
    int rounds = 0;
    const auto start = Clock::now();
    while (!game.winner()) {
        if (game.phase() == Phase::awaiting_deal) {
            auto tiles = Domino::all();
            std::shuffle(tiles.begin(), tiles.end(), deals);
            if (!game.deal(tiles)) throw std::logic_error("rejected paired deal");
            for (auto* player : players) player->start_round();
            ++rounds;
        }
        Action action = PlayHighestDouble{};
        if (const auto seat = game.active_seat()) {
            const auto i = static_cast<std::size_t>(*seat);
            auto& player = *players[i];
            const auto legal = game.legal_actions();
            const auto winning = std::ranges::find_if(legal, [&](const Action& option) {
                const auto* move = std::get_if<Move>(&option);
                if (!move) return false;
                const int points = game.board().place(move->tile, move->direction)->score();
                return points % 5 == 0 && points + game.player(*seat).score >= game.target_score();
            });
            if (winning != legal.end()) {
                action = *winning;
            } else if (game.board().size() == 0 && legal.size() > 1) {
                const auto opening_start = Clock::now();
                int depth = 0;
                double prep = 0;
                if (*seat == shared) {
                    auto& random = i == 0 ? first_random : second_random;
                    const auto& hand = game.player(*seat).hand;
                    const auto opponent = public_models::other(*seat);
                    const HandCandidates belief(*seat, hand, game.player(opponent).hand.size());
                    const auto samples = belief.sample_for_search(game, 64, random);
                    const auto result = search_shared_opening(game, samples.worlds, seeds[i], 1,
                        player.search_options(), opening_start + std::chrono::seconds(jellyfish ? 10 : 14),
                        jellyfish, *seat);
                    action = result.chosen ? *result.chosen : choose_greedy_action(game, random).value();
                    depth = result.depth;
                    prep = result.prep_seconds;
                } else {
                    TimedSearchResult diagnostic;
                    action = player.choose({}, std::nullopt, &diagnostic);
                    depth = diagnostic.depth;
                }
                std::osyncstream(timings) << seed << ',' << static_cast<int>(shared) << ',' << rounds << ','
                    << (*seat == shared) << ',' << depth << ',' << describe(action) << ',' << prep << ','
                    << std::chrono::duration<double>(Clock::now() - opening_start).count() << '\n' << std::flush_emit;
            } else {
                if (player.needs_inference()) player.infer();
                action = player.choose();
            }
        }
        std::array<std::optional<Game>, 2> before;
        for (std::size_t i = 0; i < players.size(); ++i) {
            if (players[i]->needs_position_before(action)) before[i] = game;
        }
        const auto event = game.apply(action).value();
        if (!event.round && !game.winner()) {
            for (std::size_t i = 0; i < players.size(); ++i) players[i]->observe(event, std::move(before[i]));
        }
    }
    std::osyncstream(std::cout) << seed << ',' << static_cast<int>(shared) << ',' << static_cast<int>(*game.winner())
        << ',' << game.player(Seat::first).score << ',' << game.player(Seat::second).score << ',' << rounds
        << ',' << std::chrono::duration<double>(Clock::now() - start).count() << '\n' << std::flush_emit;
}

void play_match(const fs::path& models, unsigned seed, int pairs, int workers, const fs::path& timing_path,
                const public_models::PublicMoveScorer* jellyfish) {
    if (pairs < 1 || workers < 1) throw std::invalid_argument("pairs and workers must be positive");
    const NeuralSearch model{ValueOrder((models / "opening.weights").string().c_str()),
                             ValueOrder((models / "specialist.weights").string().c_str()),
                             ValueOrder((models / "late.weights").string().c_str())};
    const WinProbability table((models / "win-probability.txt").string().c_str(), MatchEnd::immediate);
    std::ofstream timings(timing_path);
    if (!timings) throw std::runtime_error("could not open opening timings");
    timings << "seed,shared_seat,round,shared_opening,depth,move,prep_seconds,seconds\n" << std::flush;
    std::cout << "seed,shared_seat,winner,first_final,second_final,rounds,seconds\n" << std::flush;
    std::atomic<int> next{0};
    std::mutex mutex;
    std::exception_ptr failure;
    {
        std::vector<std::jthread> threads;
        for (int worker = 0; worker < std::min(pairs, workers); ++worker) {
            threads.emplace_back([&] {
                try {
                    for (int pair = next.fetch_add(1); pair < pairs; pair = next.fetch_add(1)) {
                        const auto seat = static_cast<Seat>(pair % 2);
                        play_pair_game(seed + pair, seat, model, table, timings, jellyfish);
                        play_pair_game(seed + pair, public_models::other(seat), model, table, timings, jellyfish);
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

}  // namespace

int main(int argc, char** argv) try {
    if ((argc == 7 || argc == 8) && std::string_view(argv[1]) == "--match") {
        std::optional<public_models::PublicMoveScorer> jellyfish;
        if (argc == 8) jellyfish.emplace(argv[7]);
        play_match(argv[2], std::stoul(argv[3]), std::stoi(argv[4]), std::stoi(argv[5]), argv[6],
                   jellyfish ? &*jellyfish : nullptr);
        return 0;
    }
    if (argc < 6 || argc > 10) throw std::invalid_argument("usage: dominoes_fusion_openings MODEL_DIR DEPTH BREADTH SEED WORKERS [OPENING_CASES [--searched-reply|--timed [SECONDS [JELLYFISH_WEIGHTS]]]]");
    const bool timed = argc >= 8 && std::string_view(argv[7]) == "--timed";
    const bool searched_reply = argc >= 8 && !timed;
    const auto budget = std::chrono::seconds(argc >= 9 ? std::stoi(argv[8]) : 90);
    if (searched_reply && std::string_view(argv[7]) != "--searched-reply") throw std::invalid_argument("unknown reply policy");
    std::optional<public_models::PublicMoveScorer> jellyfish;
    if (argc == 10) {
        if (!timed) throw std::invalid_argument("Jellyfish weights require --timed");
        jellyfish.emplace(argv[9]);
    }
    const fs::path models = argv[1];
    const int depth = std::stoi(argv[2]);
    const int breadth = std::stoi(argv[3]);
    const unsigned seed = std::stoul(argv[4]);
    const int workers = std::stoi(argv[5]);
    if (depth < 1 || breadth < 1 || workers < 1 || budget.count() < 1) throw std::invalid_argument("limits must be positive");
    const NeuralSearch model{ValueOrder((models / "opening.weights").string().c_str()),
                             ValueOrder((models / "specialist.weights").string().c_str()),
                             ValueOrder((models / "late.weights").string().c_str())};
    const WinProbability table((models / "win-probability.txt").string().c_str(), MatchEnd::immediate);
    const auto phases = model.phases();
    auto options = model.options(phases);
    options.round_value = std::cref(table);
    std::vector<Opening> cases{
        Opening{"iq3", 190, 200, {{{6,6},{6,4},{6,2},{6,1},{5,3},{4,0},{1,1}}},
                {{1,1}, Direction::left}, {{3,1}, Direction::left}},
        Opening{"audit", 185, 205, {{{6,6},{6,5},{6,4},{6,3},{5,1},{3,0},{5,5}}},
                {{5,5}, Direction::left}, {{5,2}, Direction::left}},
    };
    if (argc >= 7) {
        std::ifstream input(argv[6]);
        cases.clear();
        for (std::string id; input >> id;) {
            int own, other;
            TileMask mask;
            if (!(input >> own >> other >> mask)) throw std::invalid_argument("invalid opening case row");
            std::array<Domino, 7> hand{Domino(0, 0), Domino(0, 0), Domino(0, 0), Domino(0, 0),
                                       Domino(0, 0), Domino(0, 0), Domino(0, 0)};
            std::size_t next = 0;
            for (auto tile : Domino::all()) {
                if (mask & tile_bit(tile)) hand.at(next++) = tile;
            }
            if (next != hand.size()) throw std::invalid_argument("opening case must have seven tiles");
            cases.push_back({id, own, other, hand, {hand.front(), Direction::left}, {hand.front(), Direction::left}});
        }
        if (!input.eof() || cases.empty()) throw std::invalid_argument("missing opening cases");
    }
    if (timed) std::cout << "position,policy,effective_depth,opening,prep_seconds,elapsed_seconds,shared_choice_weight,independent_opening\n";
    else std::cout << std::fixed << std::setprecision(5)
              << "position,seed,followup_depth,reply_policy,opening,worlds,groups,single_world_groups,multi_world_choice_groups,multi_world_choice_weight,per_world_win_percent,shared_win_percent,gap_pp,seconds\n";
    std::cerr << std::fixed << std::setprecision(5)
              << "position,seed,followup_depth,opening,observation,worlds,followup,shared_win_percent,gap_pp\n";
    bool shared_first = false;
    for (const auto& opening : cases) {
        auto deal = Domino::all();
        std::stable_partition(deal.begin(), deal.end(), [&](Domino tile) {
            return std::ranges::find(opening.hand, tile) != opening.hand.end();
        });
        Game position(opening.own_score, opening.opponent_score, Seat::first, 250, MatchEnd::immediate);
        if (!position.deal(deal)) throw std::logic_error("invalid pilot deal");
        const HandCandidates belief(Seat::first, position.player(Seat::first).hand, 7);
        std::mt19937 random(seed);
        const auto samples = belief.sample_for_search(position, breadth, random, false);
        if (timed) {
            time_opening(opening, position, samples.worlds, seed, workers, options, budget, shared_first,
                         jellyfish ? &*jellyfish : nullptr);
            shared_first = !shared_first;
            continue;
        }
        if (argc == 6) {
            evaluate(opening, position, samples.worlds, opening.opening, seed, depth, workers, options, true, false, budget);
        }
        for (const auto& action : position.legal_actions()) {
            evaluate(opening, position, samples.worlds, std::get<Move>(action), seed, depth, workers, options, false, searched_reply, budget);
        }
    }
} catch (const std::exception& error) {
    std::cerr << error.what() << '\n';
    return 1;
}
