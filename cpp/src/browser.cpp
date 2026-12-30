#include "dominoes/decision_log.hpp"
#include "dominoes/computer_player.hpp"
#include "dominoes/public_models.hpp"

#include <emscripten/emscripten.h>

#include <algorithm>
#include <chrono>
#include <sstream>
#include <stdexcept>
#include <string>

EM_JS(void, publish_position_analysis, (const char* json), {
    if (Module.onPositionDepth) Module.onPositionDepth(UTF8ToString(json));
});

namespace {

using namespace dominoes;

constexpr Seat human = Seat::first;
constexpr Seat robot = Seat::second;
constexpr int draw = 4;
constexpr int pass = 5;
constexpr const char* directions[]{"left", "right", "up", "down"};
std::optional<NeuralSearch> neural_models;
std::optional<WinProbability> win_probability;
MatchEnd model_ending = MatchEnd::finish_round;
enum class Opponent { bonefish = 1, jellyfish };
std::optional<public_models::HandRanker> hand_ranker;
std::optional<public_models::PublicMoveScorer> jellyfish_opening, jellyfish_one, jellyfish_later, jellyfish_late;
constexpr auto late_public_cutoff = 12;
constexpr auto jellyfish_budget = std::chrono::milliseconds(1000);

class AnalysisHistory {
public:
    void observe(const Game& before, const TurnResult& result) {
        const auto drawn = result.actor == human && std::holds_alternative<Draw>(result.action)
            ? std::optional{before.boneyard().front()} : std::nullopt;
        events.push_back(public_models::event_features(public_models::features(before, human),
                                                      result, human, drawn));
        if (result.actor == robot && std::holds_alternative<Move>(result.action)) ++opponent_moves;
    }

    std::vector<SearchSample> sample(const Game& position, const HandCandidates& belief,
                                     std::size_t breadth, std::mt19937& random) const {
        if (!opponent_moves || !hand_ranker) {
            return belief.sample_for_search(position, breadth, random, false).worlds;
        }
        return belief.sample_reweighted(position, breadth, random, [&](std::span<SearchSample> hands) {
            hand_ranker->reweight(public_models::features(position, human), events, hands);
        }).worlds;
    }

    std::size_t inferred_moves() const { return hand_ranker ? opponent_moves : 0; }

private:
    std::vector<public_models::Event> events;
    std::size_t opponent_moves = 0;
};

struct Session {
    struct ReplayRound {
        Game deal;
        std::vector<Action> actions;
    };
    struct RoundSummary {
        std::size_t turn;
        int human_score;
        int bot_score;
        int outcome;
    };
    struct ReplayTurn {
        Game position;
        TurnResult played;
        std::optional<Domino> previous_tile;
        std::optional<TurnResult> previous_action;
        std::vector<SearchSample> worlds;
        std::vector<ScoredAction> scores;
        int depth = 0;
        int target_depth = 3;
        bool done = false;
        bool settled = false;
        bool round_end_frame = false;
        std::size_t inferred_moves = 0;
    };
    Game game;
    std::vector<ReplayRound> replay;
    std::size_t replay_size = 0;
    std::vector<std::size_t> decision_turns;
    std::vector<RoundSummary> round_summaries;
    std::optional<ReplayTurn> review;
    std::mt19937 random;
    std::string notice;
    std::string last_turn_notice;
    std::optional<Domino> last_played;
    int turn_draws = 0;
    std::array<int, 2> last_points{};
    std::optional<RoundResult> last_round;
    bool debug;
    std::ostringstream decision_log;
    ComputerPlayer bot;
    Opponent opponent;
    std::vector<public_models::Event> history;

    bool uses_public_scorer() const {
        return opponent == Opponent::jellyfish && game.board().size() <= late_public_cutoff;
    }

    bool needs_inference() const {
        return !uses_public_scorer() && bot.needs_inference();
    }

    const char* opponent_name() const {
        return opponent == Opponent::jellyfish ? "Jellyfish" : "Bonefish";
    }

    static MoveSearchSettings move_search_settings(Opponent opponent, MatchEnd ending) {
        if (opponent == Opponent::bonefish && ending == MatchEnd::immediate) return {256, true};
        return {};
    }

    Action choose() {
        const auto tiles = game.board().size();
        const bool uses_scorer = uses_public_scorer();
        const bool order_for_search = move_search_settings(opponent, game.match_end()).exact_root_bounds &&
            tiles <= late_public_cutoff;
        if (!uses_scorer && !order_for_search) {
            if (debug) decision_log << "Search at " << tiles << " tiles\n";
            return bot.choose();
        }
        const auto legal = game.legal_actions();
        if (legal.size() == 1) return legal.front();
        const auto& scorer = tiles == 0 ? jellyfish_opening.value() :
            tiles == 1 ? jellyfish_one.value() :
            tiles <= public_models::jellyfish_last_scored_board_size ? jellyfish_later.value() : jellyfish_late.value();
        if (debug) decision_log << (uses_scorer ? "Public move scorer at " : "Public root ordering at ") << tiles << " tiles\n";
        auto scores = scorer.scores(game, robot, history, legal, &hand_ranker.value());
        if (uses_scorer) return std::ranges::max(scores, {}, &ScoredAction::score).action;
        std::ranges::stable_sort(scores, std::ranges::greater{}, &ScoredAction::score);
        std::vector<Action> ordered;
        ordered.reserve(scores.size());
        for (const auto& scored : scores) ordered.push_back(scored.action);
        return bot.choose(ordered);
    }

    Session(unsigned seed, Opponent opponent, bool debug, int target, MatchEnd ending)
        : game(0, 0, std::nullopt, target, ending), random(seed), debug(debug),
          bot(game, random, seed, Strength::fast, neural_models.value(), win_probability.value(),
              debug ? &decision_log : nullptr, 1, robot, opponent == Opponent::jellyfish ? std::optional{jellyfish_budget} : std::nullopt,
              move_search_settings(opponent, ending)),
          opponent(opponent) {
        if (debug) decision_log << "Game seed " << seed << '\n';
    }

    void deal() {
        last_played.reset();
        last_round.reset();
        turn_draws = 0;
        last_points = {};
        auto tiles = Domino::all();
        std::shuffle(tiles.begin(), tiles.end(), random);
        if (!game.deal(tiles)) throw std::logic_error("Engine rejected the deal");
        replay.push_back({game, {}});
        bot.start_round();
        history.clear();
    }

    void show_turn_notice(std::string latest, bool completed) {
        notice = last_turn_notice.empty() ? latest : last_turn_notice + "\\n\\n" + latest;
        if (completed) last_turn_notice = std::move(latest);
    }

    void announce(const TurnResult& result) {
        if (result.placement) last_played = result.placement->tile;
        last_round = result.round;
        last_points = {};
        if (!result.actor) {
            show_turn_notice("Nobody had a double. Redealing.", true);
            return;
        }
        const auto name = [this](Seat seat) { return seat == human ? "You" : opponent_name(); };
        std::ostringstream out;
        const bool drew = std::holds_alternative<Draw>(result.action);
        if (drew) ++turn_draws;
        if (turn_draws > 0) {
            out << name(*result.actor) << " drew " << turn_draws << (turn_draws == 1 ? " tile" : " tiles");
            if (drew) {
                show_turn_notice(out.str(), false);
                return;
            }
            out << "\\n";
            turn_draws = 0;
        }
        out << name(*result.actor) << ' ';
        if (result.placement) {
            const auto& move = *result.placement;
            out << "played [" << move.tile.high() << ',' << move.tile.low() << ']';
            if (std::holds_alternative<PlayHighestDouble>(result.action)) out << " to start the round";
            else out << ' ' << directions[static_cast<int>(move.direction)];
        } else {
            out << "passed";
        }
        if (result.round) out << (result.round->reason == RoundEnd::locked ? "\\nLocked round." : "\\nDominoes!");
        for (auto seat : {human, robot}) {
            int points = result.actor == seat ? result.play_points : 0;
            if (result.round && result.round->bonus_recipient == seat) points += result.round->bonus;
            last_points[static_cast<int>(seat)] = points;
            if (points > 0) out << "\\n" << name(seat) << " scored " << points << " points";
        }
        show_turn_notice(out.str(), true);
    }

    bool apply(const Action& action) {
        std::optional<Game> before;
        // Update hard hand constraints during Jellyfish's scorer-only turns.
        if (bot.needs_position_before(action) &&
            (opponent != Opponent::jellyfish || game.board().size() >= late_public_cutoff)) before = game;
        const auto context = public_models::features(game, robot);
        const auto drawn = std::holds_alternative<Draw>(action) && !game.boneyard().empty()
            ? std::optional{game.boneyard().front()} : std::nullopt;
        const bool decision = game.active_seat() == human && std::holds_alternative<Move>(action)
                              && game.legal_actions().size() > 1;
        const auto result = game.apply(action);
        if (!result) return false;
        announce(*result);
        replay.back().actions.push_back(action);
        if (decision) decision_turns.push_back(replay_size);
        if (result->round || game.winner()) {
            const int outcome = !result->round ? -2
                : result->round->reason == RoundEnd::locked ? -1 : static_cast<int>(*result->actor);
            round_summaries.push_back({replay_size, game.player(human).score,
                                       game.player(robot).score, outcome});
        }
        ++replay_size;
        if (!game.winner()) bot.observe(*result, std::move(before));
        if (game.phase() == Phase::playing) {
            history.push_back(public_models::event_features(context, *result, robot, drawn));
        }
        return true;
    }

    bool open_review(std::size_t index, bool after_action = false) {
        for (const auto& round : replay) {
            if (index >= round.actions.size()) {
                index -= round.actions.size();
                continue;
            }
            Game position = round.deal;
            HandCandidates belief(human, position.player(human).hand,
                                  position.player(robot).hand.size(), false);
            std::optional<Domino> previous_tile;
            std::optional<TurnResult> previous_action;
            AnalysisHistory observations;
            for (std::size_t i = 0; i < index; ++i) {
                const auto before = position;
                const auto result = position.apply(round.actions[i]).value();
                observations.observe(before, result);
                belief.observe(position, result);
                if (result.placement) previous_tile = result.placement->tile;
                previous_action = result;
            }
            auto after = position;
            const auto played = after.apply(round.actions[index]).value();
            ReplayTurn turn{std::move(position), played, previous_tile, previous_action, {}, {}};
            if (after_action) {
                if (!played.round && !after.winner()) return false;
                turn.position = std::move(after);
                turn.previous_action = played;
                if (played.placement) turn.previous_tile = played.placement->tile;
                turn.round_end_frame = true;
                turn.done = true;
                review = std::move(turn);
                return true;
            }
            if (turn.position.active_seat() == human && turn.position.phase() == Phase::playing) {
                for (const auto& action : turn.position.legal_actions()) turn.scores.push_back({action, 0});
                if (turn.scores.size() > 1) {
                    // Sample using what the player knew at this turn.
                    std::mt19937 sample_random(static_cast<unsigned>(index));
                    turn.worlds = observations.sample(turn.position, belief, 24, sample_random);
                    turn.inferred_moves = observations.inferred_moves();
                }
            }
            turn.done = turn.worlds.empty();
            review = std::move(turn);
            return true;
        }
        return false;
    }

    enum class ReviewSearch { step, overview, recheck, full };

    void deepen_review(ReviewSearch mode = ReviewSearch::step) {
        auto& turn = review.value();
        const bool full = mode == ReviewSearch::full;
        const bool automatic = mode == ReviewSearch::overview || mode == ReviewSearch::recheck;
        if (turn.worlds.empty() || (!full && turn.done)) return;
        using Clock = std::chrono::steady_clock;
        const auto deadline = full ? Clock::time_point::max()
            : Clock::now() + std::chrono::seconds(mode == ReviewSearch::recheck ? 12 : automatic ? 2 : 1);
        const auto options = bot.search_options();
        const int limit = NeuralSearch::max_depth(turn.position);
        const int max_depth = full ? limit : std::min(19, limit);
        const int target = std::min(max_depth, turn.target_depth);
        auto result = full && turn.position.board().size() >= 6
            ? search_to_round_end(turn.position, human, turn.worlds, deadline, 1, options)
            : search_until(turn.position, human, full || automatic ? limit : target,
                           turn.worlds, deadline, 1, options);
        if (!result.scores.empty() && result.depth > turn.depth) {
            turn.depth = result.depth;
            turn.scores = std::move(result.scores);
            std::stable_sort(turn.scores.begin(), turn.scores.end(),
                             [](const auto& a, const auto& b) { return a.score > b.score; });
        }
        turn.done = full || automatic || result.timed_out || result.reached_round_end || target == max_depth;
        turn.settled = result.reached_round_end;
        turn.target_depth += 4;
    }

    std::optional<Move> immediate_winning_move() const {
        if (game.match_end() != MatchEnd::immediate || game.active_seat() != robot) return std::nullopt;
        const int needed = game.target_score() - game.player(robot).score;
        for (const auto& move : game.legal_moves()) {
            const int points = game.board().place(move.tile, move.direction)->score();
            if (points >= needed && points % 5 == 0) return move;
        }
        return std::nullopt;
    }

    int advance() {
        if (const auto winning = immediate_winning_move()) {
            if (debug) {
                decision_log << "Immediate win. Chosen: ";
                log_action(decision_log, *winning);
                decision_log << '\n';
            }
            apply(*winning);
            return 0;
        }
        if (needs_inference()) {
            if (opponent == Opponent::bonefish && game.active_seat() == robot &&
                bot.has_pending_move_inference() && game.legal_moves().size() > 1) {
                bot.prepare_learned_samples([&](std::span<SearchSample> samples) {
                    hand_ranker->reweight(public_models::features(game, robot), history, samples);
                    if (debug) decision_log << "GRU scored " << samples.size() << " candidate hands\n";
                }, true, true);
            } else {
                bot.infer();
            }
        } else if (game.phase() == Phase::awaiting_deal) {
            deal();
        } else if (game.phase() == Phase::awaiting_highest_double) {
            apply(PlayHighestDouble{});
        } else if (game.phase() == Phase::playing && game.active_seat() == robot) {
            const auto chosen = choose();
            int minimum_ms = 0;
            if (!std::holds_alternative<Pass>(chosen)) {
                const bool forced_placement_after_draw = turn_draws > 0 && std::holds_alternative<Move>(chosen)
                    && (game.board().shape() == BoardShape::spinner_only || game.legal_moves().size() == 1);
                minimum_ms = std::holds_alternative<Draw>(chosen) || forced_placement_after_draw
                    ? 450 : opponent == Opponent::jellyfish ? static_cast<int>(jellyfish_budget.count()) : static_cast<int>(bot.move_budget().count());
            }
            if (debug) {
                decision_log << "Chosen: ";
                log_action(decision_log, chosen);
                decision_log << '\n';
            }
            apply(chosen);
            if (game.winner() || (last_round && last_round->reason == RoundEnd::dominoes)) return 0;
            return minimum_ms;
        }
        return 0;
    }
};

std::optional<Session> session;
std::string response;
std::string decision_log_response;

template <typename Range, typename Write>
void write_array(std::ostream& out, const Range& values, Write write) {
    out << '[';
    bool first = true;
    for (const auto& value : values) {
        if (!first) out << ',';
        first = false;
        write(value);
    }
    out << ']';
}

int seat_id(std::optional<Seat> seat) {
    return seat ? static_cast<int>(*seat) : -1;
}

void write_board(std::ostream& out, const Board& board, int last_played) {
    out << "\"lastPlayed\":" << last_played
        << ",\"spinner\":" << (board.spinner() ? static_cast<int>(board.spinner()->tile().id()) : -1)
        << ",\"chains\":[";
    for (int i = 0; i < draw; ++i) {
        if (i) out << ',';
        write_array(out, board.chain(static_cast<Direction>(i)), [&](const auto& tile) {
            out << '[' << tile.exposed_pip() << ',' << tile.reversed().exposed_pip() << ']';
        });
    }
    out << ']';
}

}  // namespace

extern "C" {

EMSCRIPTEN_KEEPALIVE int load_neural_models(const char* opening_weights, const char* midgame_weights,
                                           const char* late_weights, const char* probability_table, int immediate) {
    try {
        std::istringstream opening(opening_weights);
        std::istringstream midgame(midgame_weights);
        std::istringstream late(late_weights);
        NeuralSearch models{ValueOrder(opening), ValueOrder(midgame), ValueOrder(late)};
        std::istringstream table(probability_table);
        const auto ending = immediate ? MatchEnd::immediate : MatchEnd::finish_round;
        WinProbability probabilities(table, ending);
        session.reset();
        neural_models.emplace(std::move(models));
        win_probability.emplace(std::move(probabilities));
        model_ending = ending;
        return 1;
    } catch (const std::exception&) {
        return 0;
    }
}

EMSCRIPTEN_KEEPALIVE int load_late_public_model(const char* weights) {
    try {
        std::istringstream input(weights);
        jellyfish_late.emplace(input);
        return 1;
    } catch (const std::exception&) {
        return 0;
    }
}

EMSCRIPTEN_KEEPALIVE int load_opponent_models(const char* opening, const char* one, const char* later, const char* ranker) {
    try {
        if (opening && one && later) {
            std::istringstream first(opening), single(one), rest(later);
            public_models::PublicMoveScorer first_model(first), single_model(single), rest_model(rest);
            jellyfish_opening.emplace(std::move(first_model));
            jellyfish_one.emplace(std::move(single_model));
            jellyfish_later.emplace(std::move(rest_model));
        }
        if (ranker) {
            std::istringstream weights(ranker);
            hand_ranker.emplace(weights);
        }
        return 1;
    } catch (const std::exception&) {
        return 0;
    }
}

EMSCRIPTEN_KEEPALIVE void start_game(unsigned seed, int opponent, int debug, int target) {
    session.emplace(seed, static_cast<Opponent>(opponent), debug != 0, target, model_ending);
    session->deal();
}

EMSCRIPTEN_KEEPALIVE const char* analyze_puzzle_mistake(const char* replay, int tile, int direction) {
    if (!win_probability || model_ending != MatchEnd::immediate) return "";
    try {
        std::istringstream input(replay);
        int opener, first, second;
        if (!(input >> opener >> first >> second) || (opener != 0 && opener != 1)) return "";
        Game game(first, second, static_cast<Seat>(opener), 250, MatchEnd::immediate);
        auto deal = Domino::all();
        for (auto& domino : deal) {
            std::size_t id;
            if (!(input >> id)) return "";
            domino = Domino::all().at(id);
        }
        if (!game.deal(deal)) return "";
        for (input >> std::ws; !input.eof(); input >> std::ws) {
            int id, arm;
            if (!(input >> id >> arm)) return "";
            Action action = Pass{};
            if (id == -2) action = Draw{};
            else if (id == -1) action = Pass{};
            else {
                if (arm < 0 || arm >= draw) return "";
                action = Move{Domino::all().at(id), static_cast<Direction>(arm)};
            }
            if (!game.apply(action)) return "";
        }
        if (game.active_seat() != Seat::first || game.boneyard().size() > 1 ||
            tile < 0 || direction < 0 || direction >= draw) return "";

        const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(8);
        SettlementSearchOptions options;
        options.round_value = std::cref(*win_probability);
        const auto choose = [&](const Game& position) -> std::optional<Action> {
            const auto legal = position.legal_actions();
            if (legal.size() == 1) return legal.front();
            if (legal.empty()) return std::nullopt;
            const auto seat = *position.active_seat();
            const auto other = seat == Seat::first ? Seat::second : Seat::first;
            const std::array world{SearchSample{position.player(other).hand, position.boneyard(), 1.0}};
            const auto result = search_to_round_end(position, seat, world, deadline, 1, options);
            if (!result.reached_round_end || result.scores.empty()) return std::nullopt;
            return std::ranges::max_element(result.scores, {}, &ScoredAction::score)->action;
        };
        const auto line = [&](Game position, Action action, std::ostream& out) {
            out << "{\"steps\":[";
            bool first_step = true;
            for (;;) {
                if (std::chrono::steady_clock::now() >= deadline) return false;
                const auto actor = position.active_seat();
                if (!actor) return false;
                const auto turn = position.apply(action);
                if (!turn) return false;
                if (!first_step) out << ',';
                first_step = false;
                out << "{\"actor\":" << static_cast<int>(*actor) << ",\"action\":[";
                if (auto move = std::get_if<Move>(&action)) {
                    out << move->tile.id() << ',' << static_cast<int>(move->direction);
                } else {
                    out << (std::holds_alternative<Draw>(action) ? "-2,-1" : "-1,-1");
                }
                out << "],\"points\":" << turn->play_points << '}';
                if (turn->round || position.winner()) {
                    const auto& round = turn->round;
                    const auto winner = position.winner();
                    const auto outcome = round ? (round->reason == RoundEnd::locked ? "Locked round" :
                        *actor == Seat::first ? "You got dominoes" : "Opponent got dominoes") :
                        *winner == Seat::first ? "You reached 250" : "Opponent reached 250";
                    const auto score = winner ? (*winner == Seat::first ? 1.0 : -1.0)
                        : (*win_probability)(position, Seat::first, *round);
                    out << "],\"scores\":[" << position.player(Seat::first).score << ','
                        << position.player(Seat::second).score << "],\"outcome\":\"" << outcome
                        << "\",\"bonus\":" << (round ? round->bonus : 0)
                        << ",\"win\":" << 50 * (1 + score) << '}';
                    return true;
                }
                const auto next = choose(position);
                if (!next) return false;
                action = *next;
            }
        };

        const auto best = choose(game);
        if (!best) return "";
        const Move played{Domino::all().at(tile), static_cast<Direction>(direction)};
        std::ostringstream out;
        out << "{\"played\":";
        if (!line(game, played, out)) return "";
        out << ",\"best\":";
        if (!line(game, *best, out)) return "";
        out << '}';
        response = out.str();
        return response.c_str();
    } catch (const std::exception&) {
        return "";
    }
}

EMSCRIPTEN_KEEPALIVE const char* analyze_position(int target, int own, int other, const char* hand,
                                                const char* history, int opener, int mode,
                                                int comparison_depth) {
    if (!neural_models || !win_probability || !supported_target(target) ||
        own < 0 || other < 0 || own >= target || other >= target ||
        own % 5 != 0 || other % 5 != 0 || opener < 0 || opener > 1) return "";
    std::istringstream input(hand);
    std::array<bool, Domino::tile_count> used{};
    std::vector<Domino> tiles;
    const auto& all = Domino::all();
    for (int i = 0; i < 7; ++i) {
        unsigned id;
        if (!(input >> id) || id >= all.size() || used[id]) return "";
        used[id] = true;
        tiles.push_back(all[id]);
    }
    input >> std::ws;
    if (!input.eof()) return "";
    Game game(own, other, static_cast<Seat>(opener), target, model_ending);
    for (auto tile : all) {
        if (!used[tile.id()]) tiles.push_back(tile);
    }
    if (!game.deal(tiles)) return "";
    HandCandidates belief(human, game.player(human).hand, game.player(robot).hand.size());
    AnalysisHistory observations;
    const auto playable_mask = [](const Game& position) {
        TileMask mask = 0;
        for (auto end : position.board().playable_masks()) mask |= end;
        return mask;
    };
    std::istringstream replay(history);
    std::ostringstream frames;
    bool first_frame = true;
    for (replay >> std::ws; !replay.eof(); replay >> std::ws) {
        int tile, direction;
        const auto actor = game.active_seat();
        if (!(replay >> tile >> direction) || !actor || direction < 0 || direction > draw) return "";
        const bool placed = direction < draw;
        const bool known_tile = placed || actor == human;
        if (known_tile ? tile < 0 || tile >= static_cast<int>(all.size()) : tile != -1) return "";
        Action action = Draw{};
        if (placed) {
            action = Move{all[tile], static_cast<Direction>(direction)};
            if (actor == robot) {
                auto compatible = belief.compatible_position(game, tile_bit(all[tile]), 0);
                if (!compatible) return "";
                game = std::move(*compatible);
            }
        } else {
            if (game.boneyard().empty()) return "";
            auto compatible = actor == human
                ? belief.compatible_position(game, 0, 0, all[tile])
                : belief.compatible_position(game, 0, playable_mask(game));
            if (!compatible) return "";
            game = std::move(*compatible);
        }
        const auto before = game;
        const auto result = game.apply(action);
        if (!result) return "";
        observations.observe(before, *result);
        belief.observe(game, *result);
        frames << (first_frame ? "" : ",");
        first_frame = false;
        if (placed) {
            frames << '{';
            write_board(frames, game.board(), tile);
            frames << '}';
        } else {
            frames << "null";
        }
    }
    const auto active = game.active_seat();
    std::ostringstream out;
    out << "{\"frames\":[" << frames.str() << "],\"active\":" << seat_id(active)
        << ",\"scores\":[" << game.player(human).score
        << ',' << game.player(robot).score << "],\"placements\":[";
    bool first = true;
    const auto write_placement = [&](Domino tile, Direction direction) {
        out << (first ? "" : ",") << '[' << tile.id() << ',' << static_cast<int>(direction) << ']';
        first = false;
    };
    if (active == human) {
        for (const auto& move : game.legal_moves()) write_placement(move.tile, move.direction);
    } else if (active == robot) {
        const auto masks = game.board().playable_masks();
        const auto possible = belief.possible_opponent_tiles();
        for (auto tile : all) {
            if (!(possible & tile_bit(tile))) continue;
            for (std::size_t direction = 0; direction < masks.size(); ++direction) {
                if (masks[direction] & tile_bit(tile)) write_placement(tile, static_cast<Direction>(direction));
            }
        }
    }
    const auto drawable = active == human && game.legal_moves().empty()
        ? belief.possible_boneyard_tiles(game) : TileMask{0};
    const bool can_draw = !game.boneyard().empty() && (drawable != 0 ||
        (active == robot && belief.compatible_position(game, 0, playable_mask(game)).has_value()));
    out << "],\"canDraw\":" << (can_draw ? "true" : "false") << ",\"drawTiles\":[";
    first = true;
    if (can_draw) {
        for (auto tile : all) {
            if (!(drawable & tile_bit(tile))) continue;
            out << (first ? "" : ",") << tile.id();
            first = false;
        }
    }
    out << "],";
    if (!mode || active != human || game.legal_moves().empty()) {
        out << "\"depth\":0,\"canDeepen\":false,\"moves\":[]}";
        response = out.str();
        return response.c_str();
    }
    std::mt19937 random(613);
    auto worlds = observations.sample(game, belief, 64, random);
    const auto phases = neural_models->phases();
    auto options = neural_models->options(phases);
    options.round_value = std::cref(*win_probability);
    const int max_depth = settlement_depth(game);
    out << "\"inferredMoves\":" << observations.inferred_moves() << ',';
    const bool deepen = mode == 2;
    using Clock = std::chrono::steady_clock;
    const auto deadline = deepen ? Clock::time_point::max()
                                           : Clock::now() + std::chrono::seconds(10);
    const auto prefix = out.str();
    const auto serialize = [&](const TimedSearchResult& search) {
        auto scores = search.scores;
        std::ranges::stable_sort(scores, std::ranges::greater{}, &ScoredAction::score);
        std::ostringstream result;
        result << prefix << "\"depth\":" << search.depth
               << ",\"canDeepen\":" << (!search.reached_round_end && search.depth < max_depth ? "true" : "false")
               << ",\"moves\":";
        write_array(result, scores, [&](const ScoredAction& move) {
            const auto& placement = std::get<Move>(move.action);
            result << "{\"tile\":" << placement.tile.id()
                   << ",\"direction\":" << static_cast<int>(placement.direction)
                   << ",\"winChance\":" << std::clamp((move.score + 1.0) / 2.0, 0.0, 1.0) << '}';
        });
        result << '}';
        return result.str();
    };
    const auto search = search_until(game, human, max_depth, worlds, deadline, 1, options,
        [&](const TimedSearchResult& result) {
            if (result.depth > comparison_depth) {
                publish_position_analysis(serialize(result).c_str());
            }
        });
    response = serialize(search);
    return response.c_str();
}

EMSCRIPTEN_KEEPALIVE const char* take_decision_log() {
    auto& log = session.value().decision_log;
    decision_log_response = std::move(log).str();
    log.str({});
    return decision_log_response.c_str();
}

EMSCRIPTEN_KEEPALIVE int advance_game() {
    return session.value().advance();
}

EMSCRIPTEN_KEEPALIVE int play_action(int tile, int direction) {
    auto& current = session.value();
    if (current.bot.has_pending_move_inference() || current.game.active_seat() != human) return 0;
    if (direction == draw) return current.apply(Draw{});
    if (direction == pass) return current.apply(Pass{});
    if (tile < 0 || tile >= static_cast<int>(Domino::tile_count) || direction < 0 || direction >= draw) return 0;
    return current.apply(Move{Domino::all()[tile], static_cast<Direction>(direction)});
}

static void write_state(std::ostream& out, const Session& current, const Session::ReplayTurn* review) {
    const auto& game = review ? review->position : current.game;
    const auto& board = game.board();
    const bool round_ended = review ? review->round_end_frame : current.last_round.has_value() || game.winner();
    const auto last_played = review ? review->previous_tile : current.last_played;
    const auto score_round = review && review->previous_action ? review->previous_action->round
                                                              : review ? std::nullopt : current.last_round;
    const auto points = [&](Seat seat) {
        if (!review) return current.last_points[static_cast<int>(seat)];
        if (!review->previous_action) return 0;
        const auto& previous = *review->previous_action;
        return (previous.actor == seat ? previous.play_points : 0) +
               (score_round && score_round->bonus_recipient == seat ? score_round->bonus : 0);
    };
    out << "{\"target\":" << game.target_score()
        << ",\"ending\":\"" << (game.match_end() == MatchEnd::immediate ? "immediate" : "finish-round") << '"'
        << ",\"phase\":" << static_cast<int>(game.phase())
        << ",\"active\":" << seat_id(game.active_seat())
        << ",\"winner\":" << seat_id(game.winner())
        << ",\"pendingInference\":" << (!review && current.needs_inference() &&
            !current.immediate_winning_move() ? "true" : "false")
        << ",\"inferenceTimedOut\":" << (current.bot.timed_out() ? "true" : "false")
        << ",\"roundEnded\":" << (round_ended ? "true" : "false")
        << ",\"notice\":\"" << (review ? "" : current.notice) << "\""
        << ",\"humanScore\":" << game.player(human).score
        << ",\"botScore\":" << game.player(robot).score
        << ",\"humanPoints\":" << points(human)
        << ",\"botPoints\":" << points(robot)
        << ",\"roundBonus\":";
    if (score_round && score_round->bonus_recipient) {
        out << "{\"seat\":" << seat_id(score_round->bonus_recipient)
            << ",\"points\":" << score_round->bonus
            << ",\"locked\":" << (score_round->reason == RoundEnd::locked ? "true" : "false") << '}';
    } else {
        out << "null";
    }
    out << ",\"humanHand\":";
    write_array(out, game.player(human).hand, [&](Domino tile) { out << tile.id(); });
    out << ",\"botHand\":";
    write_array(out, game.player(robot).hand, [&](Domino tile) {
        out << (round_ended ? static_cast<int>(tile.id()) : -1);
    });
    out << ",\"boneyard\":" << game.boneyard().size() << ',';
    write_board(out, board, last_played ? static_cast<int>(last_played->id()) : -1);
    out << ",\"actions\":";
    const bool human_turn = !review && game.active_seat() == human && !current.bot.has_pending_move_inference();
    const auto actions = human_turn ? game.legal_actions() : std::vector<Action>{};
    write_array(out, actions, [&](const Action& action) {
        if (const auto* move = std::get_if<Move>(&action)) {
            out << '[' << move->tile.id() << ',' << static_cast<int>(move->direction) << ']';
        } else {
            out << "[-1," << (std::holds_alternative<Draw>(action) ? draw : pass) << ']';
        }
    });
    out << ",\"boardMoves\":";
    // The search deduplicates equivalent moves, but players can use any physical end.
    auto moves = human_turn ? game.legal_moves() : std::vector<Move>{};
    if (board.shape() == BoardShape::empty || board.shape() == BoardShape::spinner_only) {
        std::erase_if(moves, [](const Move& move) { return move.direction != Direction::left; });
    }
    write_array(out, moves, [&](const Move& move) {
        out << '[' << move.tile.id() << ',' << static_cast<int>(move.direction) << ']';
    });
    out << '}';
}

EMSCRIPTEN_KEEPALIVE const char* game_state() {
    std::ostringstream out;
    write_state(out, session.value(), nullptr);
    response = out.str();
    return response.c_str();
}

EMSCRIPTEN_KEEPALIVE int open_review(int index) {
    // Negative frame IDs represent the settled board after the corresponding action.
    return session->game.winner() && session->open_review(
        static_cast<std::size_t>(index < 0 ? -(index + 1) : index), index < 0);
}

EMSCRIPTEN_KEEPALIVE void deepen_review() {
    session.value().deepen_review();
}

// The background worker reconstructs the selected turn with the same round
// history and samples. Its input ends at the selected action.
EMSCRIPTEN_KEEPALIVE const char* review_history(int index) {
    if (index < 0 || !session->game.winner() || static_cast<std::size_t>(index) >= session->replay_size) return "";
    auto remaining = static_cast<std::size_t>(index) + 1;
    std::ostringstream out;
    out << "target " << session->game.target_score() << ' ';
    if (session->game.match_end() == MatchEnd::immediate) out << "immediate ";
    for (const auto& round : session->replay) {
        for (auto seat : {human, robot}) {
            for (auto tile : round.deal.player(seat).hand) out << tile.id() << ' ';
        }
        for (auto tile : round.deal.boneyard()) out << tile.id() << ' ';
        const auto count = std::min(remaining, round.actions.size());
        out << count << ' ';
        for (const auto& action : std::span(round.actions).first(count)) {
            if (const auto* move = std::get_if<Move>(&action)) {
                out << static_cast<int>(move->direction) << ' ' << move->tile.id() << ' ';
            } else {
                out << (std::holds_alternative<Draw>(action) ? draw :
                        std::holds_alternative<Pass>(action) ? pass : 6) << ' ';
            }
        }
        remaining -= count;
        if (remaining == 0) break;
    }
    response = out.str();
    return response.c_str();
}

EMSCRIPTEN_KEEPALIVE int load_review_history(const char* history) {
    std::istringstream in(history);
    int target = 150;
    in >> std::ws;
    if (in.peek() == 't') {
        std::string key;
        if (!(in >> key >> target) || key != "target" || !supported_target(target)) return 0;
    }
    auto ending = MatchEnd::finish_round;
    in >> std::ws;
    if (in.peek() == 'i') {
        std::string key;
        if (!(in >> key) || key != "immediate") return 0;
        ending = MatchEnd::immediate;
    }
    if (ending != model_ending) return 0;
    session.emplace(0, Opponent::bonefish, false, target, ending);
    auto& current = *session;
    for (in >> std::ws; !in.eof(); in >> std::ws) {
        auto tiles = Domino::all();
        for (auto& tile : tiles) {
            unsigned id;
            if (!(in >> id) || id >= tiles.size()) return 0;
            tile = Domino::all()[id];
        }
        if (!current.game.deal(tiles)) return 0;
        current.replay.push_back({current.game, {}});
        unsigned count;
        if (!(in >> count)) return 0;
        for (unsigned i = 0; i < count; ++i) {
            int kind;
            if (!(in >> kind) || kind < 0 || kind > 6) return 0;
            Action action = PlayHighestDouble{};
            if (kind < draw) {
                unsigned id;
                if (!(in >> id) || id >= tiles.size()) return 0;
                action = Move{Domino::all()[id], static_cast<Direction>(kind)};
            } else if (kind == draw) action = Draw{};
            else if (kind == pass) action = Pass{};
            if (!current.apply(action)) return 0;
        }
    }
    return 1;
}

EMSCRIPTEN_KEEPALIVE int analyze_review(const char* history, int index) {
    if (index < 0 || !load_review_history(history) ||
        !session->open_review(index)) return 0;
    session->deepen_review(Session::ReviewSearch::full);
    return 1;
}

EMSCRIPTEN_KEEPALIVE const char* review_overview() {
    const auto& current = session.value();
    std::ostringstream out;
    out << "{\"count\":" << current.replay_size << ",\"decisions\":";
    write_array(out, current.decision_turns, [&](std::size_t index) { out << index; });
    out << ",\"rounds\":";
    write_array(out, current.round_summaries, [&](const auto& round) {
        out << "{\"turn\":" << round.turn << ",\"human\":" << round.human_score
            << ",\"bonefish\":" << round.bot_score << ",\"outcome\":" << round.outcome << '}';
    });
    out << '}';
    response = out.str();
    return response.c_str();
}

EMSCRIPTEN_KEEPALIVE int overview_decision(int index, int recheck) {
    if (index < 0 || !open_review(index)) return 0;
    session->deepen_review(recheck ? Session::ReviewSearch::recheck : Session::ReviewSearch::overview);
    return 1;
}
EMSCRIPTEN_KEEPALIVE const char* review_state() {
    const auto& current = session.value();
    const auto& turn = current.review.value();
    const auto write_action = [](std::ostream& out, const Action& action) {
        if (const auto* move = std::get_if<Move>(&action)) {
            out << '[' << move->tile.id() << ',' << static_cast<int>(move->direction) << ']';
        } else {
            const int kind = std::holds_alternative<Draw>(action) ? draw :
                             std::holds_alternative<Pass>(action) ? pass : 6;
            out << "[-1," << kind << ']';
        }
    };
    const Action played = turn.played.placement ? Action{*turn.played.placement} : turn.played.action;
    const auto* played_move = std::get_if<Move>(&played);
    const auto equivalent = played_move && !turn.scores.empty()
        ? std::optional{turn.position.canonical_move(*played_move)} : std::nullopt;
    const bool enough_depth = turn.depth >= 7 || turn.settled;
    constexpr double mistake_gap = 0.04;
    constexpr double blunder_gap = 0.12;
    const auto win_chance = [](double score) { return std::clamp((score + 1.0) / 2.0, 0.0, 1.0); };
    std::ostringstream out;
    out << "{\"state\":";
    write_state(out, current, &turn);
    out << ",\"count\":" << current.replay_size << ",\"decisions\":";
    write_array(out, current.decision_turns, [&](std::size_t index) { out << index; });
    out << ",\"depth\":" << turn.depth;
    if (turn.inferred_moves) out << ",\"inferredMoves\":" << turn.inferred_moves;
    out
        << ",\"canDeepen\":" << (!turn.worlds.empty() && !turn.settled &&
            turn.depth < NeuralSearch::max_depth(turn.position) ? "true" : "false")
        << ",\"settled\":" << (turn.settled ? "true" : "false")
        << ",\"actor\":" << seat_id(turn.played.actor)
        << ",\"ranked\":" << (enough_depth ? "true" : "false")
        << ",\"done\":" << (turn.done ? "true" : "false") << ",\"played\":";
    write_action(out, played);
    out << ",\"moves\":";
    std::optional<double> played_gap;
    write_array(out, turn.scores, [&](const ScoredAction& option) {
        const auto* move = std::get_if<Move>(&option.action);
        const bool chosen = move ? equivalent && *move == *equivalent
                                 : option.action.index() == played.index();
        const double gap = (turn.scores.front().score - option.score) / 2.0;
        if (chosen) played_gap = gap;
        const bool weaker = enough_depth && gap >= mistake_gap;
        out << "{\"action\":";
        write_action(out, chosen ? played : option.action);
        out << ",\"played\":" << (chosen ? "true" : "false")
            << ",\"weaker\":" << (weaker ? "true" : "false");
        if (enough_depth) out << ",\"winChance\":" << win_chance(option.score);
        out << '}';
    });
    if (turn.scores.size() > 1) {
        const char* judgment = "uncertain";
        if (played_gap && enough_depth) {
            if (*played_gap < 5e-10) judgment = "best";
            else if (*played_gap < mistake_gap) judgment = "reasonable";
            else if (turn.settled || turn.depth >= 11) judgment = *played_gap >= blunder_gap ? "blunder" : "mistake";
        }
        out << ",\"judgment\":{\"result\":\"" << judgment << "\",\"gap\":" << played_gap.value_or(0) << '}';
    }
    out << '}';
    response = out.str();
    return response.c_str();
}

}  // extern "C"
