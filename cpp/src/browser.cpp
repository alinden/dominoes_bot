#include "dominoes/decision_log.hpp"
#include "dominoes/greedy.hpp"
#include "dominoes/hand_candidates.hpp"
#include "dominoes/neural_search.hpp"

#include <emscripten/emscripten.h>

#include <algorithm>
#include <chrono>
#include <sstream>
#include <stdexcept>
#include <string>

namespace {

using namespace dominoes;

constexpr Seat human = Seat::first;
constexpr Seat robot = Seat::second;
constexpr int draw = 4;
constexpr int pass = 5;
constexpr const char* directions[]{"left", "right", "up", "down"};
std::optional<NeuralSearch> neural_models;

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
        std::vector<SearchSample> worlds;
        std::vector<ScoredAction> scores;
        int depth = 0;
        int target_depth = 3;
        bool done = false;
        bool settled = false;
    };
    struct SkippedMove {
        Game before;
        Move move;
        TileMask removed_before;
    };

    Game game;
    std::vector<ReplayRound> replay;
    std::size_t replay_size = 0;
    std::vector<std::size_t> decision_turns;
    std::vector<RoundSummary> round_summaries;
    std::optional<ReplayTurn> review;
    std::mt19937 random;
    std::mt19937 inference_random;
    std::optional<HandCandidates> candidates;
    std::optional<Game> before;
    std::optional<TurnResult> pending;
    std::vector<SkippedMove> skipped_moves;
    TileMask known_removed = 0;
    int human_draws = 0;
    bool inference_completed = false;
    std::string notice;
    std::optional<Domino> last_played;
    int bonefish_draws = 0;
    std::array<int, 2> last_points{};
    bool round_ended = false;
    bool inference_timed_out = false;
    bool fast;
    bool debug;
    std::ostringstream decision_log;

    Session(unsigned seed, bool fast, bool debug)
        : random(seed), inference_random(seed ^ 0x9e3779b9U), fast(fast), debug(debug) {
        if (debug) decision_log << "Game seed " << seed << '\n';
    }

    void clear_lookback() {
        skipped_moves.clear();
        known_removed = 0;
    }

    void deal() {
        last_played.reset();
        round_ended = false;
        inference_timed_out = false;
        inference_completed = false;
        human_draws = 0;
        clear_lookback();
        bonefish_draws = 0;
        last_points = {};
        auto tiles = Domino::all();
        std::shuffle(tiles.begin(), tiles.end(), random);
        if (!game.deal(tiles)) throw std::logic_error("Engine rejected the deal");
        replay.push_back({game, {}});
        candidates.emplace(robot, game.player(robot).hand, game.player(human).hand.size(), true);
    }

    void announce(const TurnResult& result) {
        if (result.placement) last_played = result.placement->tile;
        round_ended = result.round.has_value();
        last_points = {};
        if (!result.actor) {
            notice = "Nobody had a double. Redealing.";
            return;
        }
        const auto name = [](Seat seat) { return seat == human ? "You" : "Bonefish"; };
        std::ostringstream out;
        const bool drew = std::holds_alternative<Draw>(result.action);
        if (result.actor == robot) {
            if (drew) ++bonefish_draws;
            if (bonefish_draws > 0) {
                out << "Bonefish drew " << bonefish_draws << (bonefish_draws == 1 ? " tile" : " tiles");
                if (drew) {
                    notice = out.str();
                    return;
                }
                out << "\\n";
                bonefish_draws = 0;
            }
        }
        out << name(*result.actor) << ' ';
        if (result.placement) {
            const auto& move = *result.placement;
            out << "played [" << move.tile.high() << ',' << move.tile.low() << ']';
            if (std::holds_alternative<PlayHighestDouble>(result.action)) out << " to start the round";
            else out << ' ' << directions[static_cast<int>(move.direction)];
        } else {
            out << (drew ? "drew a tile" : "passed");
        }
        if (result.round) out << (result.round->reason == RoundEnd::locked ? "\\nLocked round." : "\\nDominoes!");
        for (auto seat : {human, robot}) {
            int points = result.actor == seat ? result.play_points : 0;
            if (result.round && result.round->bonus_recipient == seat) points += result.round->bonus;
            last_points[static_cast<int>(seat)] = points;
            if (points > 0) out << "\\n" << name(seat) << " scored " << points << " points";
        }
        notice = out.str();
    }

    bool apply(const Action& action) {
        const bool infer = candidates && game.active_seat() == human &&
                           std::holds_alternative<Move>(action);
        if (infer) before = game;
        const bool decision = game.active_seat() == human && std::holds_alternative<Move>(action)
                              && game.legal_actions().size() > 1;
        const auto result = game.apply(action);
        if (!result) {
            before.reset();
            return false;
        }
        announce(*result);
        replay.back().actions.push_back(action);
        if (decision) decision_turns.push_back(replay_size);
        if (result->round) {
            const int outcome = result->round->reason == RoundEnd::locked ? -1
                : static_cast<int>(*result->actor);
            round_summaries.push_back({replay_size, game.player(human).score,
                                       game.player(robot).score, outcome});
        }
        ++replay_size;
        inference_timed_out = false;
        if (result->actor == human) {
            if (std::holds_alternative<Draw>(action) && ++human_draws == 2) clear_lookback();
            if (std::holds_alternative<Pass>(action) && human_draws > 0) {
                clear_lookback();
                human_draws = 0;
            }
        }
        if (infer && !result->round) {
            pending = result;
        } else if (candidates) {
            before.reset();
            candidates->observe(game, *result);
        }
        return true;
    }

    bool open_review(std::size_t index) {
        for (const auto& round : replay) {
            if (index >= round.actions.size()) {
                index -= round.actions.size();
                continue;
            }
            Game position = round.deal;
            HandCandidates belief(human, position.player(human).hand,
                                  position.player(robot).hand.size(), false);
            std::optional<Domino> previous_tile;
            for (std::size_t i = 0; i < index; ++i) {
                const auto result = position.apply(round.actions[i]).value();
                belief.observe(position, result);
                if (result.placement) previous_tile = result.placement->tile;
            }
            auto after = position;
            const auto played = after.apply(round.actions[index]).value();
            ReplayTurn turn{std::move(position), played, previous_tile, {}, {}};
            if (turn.position.active_seat() == human && turn.position.phase() == Phase::playing) {
                for (const auto& action : turn.position.legal_actions()) turn.scores.push_back({action, 0});
                if (turn.scores.size() > 1) {
                    // Sample using what the player knew at this turn.
                    std::mt19937 sample_random(static_cast<unsigned>(index));
                    turn.worlds = belief.sample_for_search(turn.position, 24, sample_random).worlds;
                }
            }
            turn.done = turn.worlds.empty();
            review = std::move(turn);
            return true;
        }
        return false;
    }

    void deepen_review(bool full = false, bool overview = false) {
        auto& turn = review.value();
        if (turn.worlds.empty() || (!full && turn.done)) return;
        using Clock = std::chrono::steady_clock;
        const auto deadline = full ? Clock::time_point::max()
            : Clock::now() + std::chrono::seconds(overview ? 2 : 1);
        const auto& model = neural_models.value();
        const auto phases = model.phases();
        const auto options = model.options(phases);
        const int limit = NeuralSearch::max_depth(turn.position);
        const int max_depth = full ? limit : std::min(19, limit);
        const int target = std::min(max_depth, turn.target_depth);
        auto result = full && turn.position.board().size() >= 6
            ? search_to_round_end(turn.position, human, turn.worlds, deadline, 1, options)
            : search_until(turn.position, human, full || overview ? limit : target,
                           turn.worlds, deadline, 1, options);
        if (!result.scores.empty() && result.depth > turn.depth) {
            turn.depth = result.depth;
            turn.scores = std::move(result.scores);
            std::stable_sort(turn.scores.begin(), turn.scores.end(),
                             [](const auto& a, const auto& b) { return a.score > b.score; });
        }
        turn.done = full || overview || result.timed_out || result.reached_round_end || target == max_depth;
        turn.settled = result.reached_round_end;
        turn.target_depth += 4;
    }

    Action choose() {
        if (debug) {
            decision_log << "Bonefish turn | " << game.board().size() << " tiles placed | You "
                         << game.player(human).score << " / Bonefish " << game.player(robot).score << '\n';
            if (candidates) candidates->log_estimates(decision_log, game.player(human).hand);
        }
        if (candidates) {
            const auto legal = game.legal_actions();
            if (legal.size() == 1) return legal.front();
            const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(fast ? 2 : 10);
            const auto samples = candidates->sample_for_search(game, 16, random);
            if (!samples.worlds.empty()) {
                const auto& model = neural_models.value();
                const auto phases = model.phases();
                const int full_depth = NeuralSearch::max_depth(game);
                const int max_depth = fast ? std::min(9, full_depth) : full_depth;
                auto search = search_until(game, robot, max_depth, samples.worlds, deadline, 1, model.options(phases));
                const auto best = std::ranges::max_element(search.scores, {}, &ScoredAction::score);
                const std::optional<Action> chosen = best == search.scores.end()
                    ? std::nullopt : std::optional<Action>(best->action);
                if (debug) {
                    if (search.timed_out) decision_log << "Move search timed out.\n";
                    if (search.reached_round_end) decision_log << "Search reached round settlement.\n";
                    if (!search.scores.empty()) log_search_scores(decision_log, search.depth, samples, search.scores);
                }
                if (chosen) return *chosen;
            }
        }
        return choose_greedy_action(game, random).value();
    }

    void infer_pending() {
        const auto start = std::chrono::steady_clock::now();
        const auto deadline = start + std::chrono::seconds(fast ? 2 : 30);
        const auto& model = neural_models.value();
        const auto phases = model.phases();
        const auto options = model.options(phases);
        const std::size_t hand_limit = fast ? 1000 : 6000;
        const auto move = std::get<Move>(pending->action);
        const auto removed_before = known_removed;
        // A single forced draw followed by a play adds and removes the same tile.
        if (human_draws != 1) known_removed |= TileMask{1} << move.tile.id();
        human_draws = 0;

        const auto complete = [](const InferenceReport& report) {
            return report.candidates >= 2 && !report.timed_out &&
                   !report.incomplete && !report.too_many_hands;
        };
        InferenceWeightLog weight_log{decision_log};
        if (debug) {
            decision_log << "Inference after ";
            log_action(decision_log, move);
            decision_log << " | " << before->board().size() << " tiles placed\n";
        }
        const auto report = candidates->observe_with_inference(
            *before, game, *pending, inference_random, deadline, 1, &options, hand_limit,
            debug ? &weight_log : nullptr);
        if (debug) {
            if (report.candidates < 2) decision_log << report.candidates << " feasible hands. No reweighting needed.\n";
            else log_inference(decision_log, report);
        }
        inference_timed_out = report.timed_out;
        if (inference_completed && complete(report)) {
            while (!skipped_moves.empty()) {
                const auto& earlier = skipped_moves.back();
                if (debug) {
                    decision_log << "Look-back revisited ";
                    log_action(decision_log, earlier.move);
                    decision_log << " | " << earlier.before.board().size() << " tiles placed\n";
                }
                const auto revisit = candidates->revisit_move(
                    earlier.before, earlier.move, known_removed & ~earlier.removed_before,
                    inference_random, deadline, 1, options, hand_limit, debug ? &weight_log : nullptr);
                if (debug) log_inference(decision_log, revisit);
                if (!complete(revisit)) {
                    inference_timed_out = revisit.timed_out;
                    break;
                }
                skipped_moves.pop_back();
            }
        }
        if (debug) {
            decision_log << "Inference seconds: "
                         << std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count()
                         << " | " << skipped_moves.size() << " moves pending look-back\n";
        }
        if (complete(report)) inference_completed = true;
        else if (report.too_many_hands || report.timed_out || report.incomplete) {
            skipped_moves.push_back({std::move(*before), move, removed_before});
        }
        before.reset();
        pending.reset();
    }

    void advance() {
        if (pending) {
            infer_pending();
        } else if (game.phase() == Phase::awaiting_deal) {
            deal();
        } else if (game.phase() == Phase::awaiting_highest_double) {
            apply(PlayHighestDouble{});
        } else if (game.phase() == Phase::playing && game.active_seat() == robot) {
            const auto chosen = choose();
            if (debug) {
                decision_log << "Chosen: ";
                log_action(decision_log, chosen);
                decision_log << '\n';
            }
            apply(chosen);
        }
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

}  // namespace

extern "C" {

EMSCRIPTEN_KEEPALIVE int load_neural_models(const char* opening_weights, const char* midgame_weights,
                                           const char* late_weights) {
    try {
        std::istringstream opening(opening_weights);
        std::istringstream midgame(midgame_weights);
        std::istringstream late(late_weights);
        NeuralSearch models{ValueOrder(opening), ValueOrder(midgame), ValueOrder(late)};
        session.reset();
        neural_models.emplace(std::move(models));
        return 1;
    } catch (const std::exception&) {
        return 0;
    }
}

EMSCRIPTEN_KEEPALIVE void start_game(unsigned seed, int fast, int debug) {
    session.emplace(seed, fast != 0, debug != 0);
    session->deal();
}

EMSCRIPTEN_KEEPALIVE const char* take_decision_log() {
    auto& log = session.value().decision_log;
    decision_log_response = std::move(log).str();
    log.str({});
    return decision_log_response.c_str();
}

EMSCRIPTEN_KEEPALIVE void advance_game() {
    session.value().advance();
}

EMSCRIPTEN_KEEPALIVE int play_action(int tile, int direction) {
    auto& current = session.value();
    if (current.pending || current.game.active_seat() != human) return 0;
    if (direction == draw) return current.apply(Draw{});
    if (direction == pass) return current.apply(Pass{});
    if (tile < 0 || tile >= static_cast<int>(Domino::tile_count) || direction < 0 || direction >= draw) return 0;
    return current.apply(Move{Domino::all()[tile], static_cast<Direction>(direction)});
}

static void write_state(std::ostream& out, const Session& current, const Session::ReplayTurn* review) {
    const auto& game = review ? review->position : current.game;
    const auto& board = game.board();
    const bool round_ended = !review && current.round_ended;
    const auto last_played = review ? review->previous_tile : current.last_played;
    out << "{\"phase\":" << static_cast<int>(game.phase())
        << ",\"active\":" << seat_id(game.active_seat())
        << ",\"winner\":" << seat_id(game.winner())
        << ",\"pendingInference\":" << (current.pending ? "true" : "false")
        << ",\"inferenceTimedOut\":" << (current.inference_timed_out ? "true" : "false")
        << ",\"roundEnded\":" << (round_ended ? "true" : "false")
        << ",\"notice\":\"" << (review ? "" : current.notice) << "\""
        << ",\"humanScore\":" << game.player(human).score
        << ",\"botScore\":" << game.player(robot).score
        << ",\"humanPoints\":" << (review ? 0 : current.last_points[static_cast<int>(human)])
        << ",\"botPoints\":" << (review ? 0 : current.last_points[static_cast<int>(robot)]) << ",\"humanHand\":";
    write_array(out, game.player(human).hand, [&](Domino tile) { out << tile.id(); });
    out << ",\"botHand\":";
    write_array(out, game.player(robot).hand, [&](Domino tile) {
        out << (round_ended ? static_cast<int>(tile.id()) : -1);
    });
    out << ",\"boneyard\":" << game.boneyard().size()
        << ",\"lastPlayed\":" << (last_played ? static_cast<int>(last_played->id()) : -1)
        << ",\"spinner\":" << (board.spinner() ? static_cast<int>(board.spinner()->tile().id()) : -1)
        << ",\"chains\":[";
    for (int i = 0; i < draw; ++i) {
        if (i) out << ',';
        write_array(out, board.chain(static_cast<Direction>(i)), [&](const auto& tile) {
            out << '[' << tile.exposed_pip() << ',' << tile.reversed().exposed_pip() << ']';
        });
    }
    out << "],\"actions\":";
    const bool human_turn = !review && game.active_seat() == human && !current.pending;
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
    return index >= 0 && session->game.winner() && session->open_review(static_cast<std::size_t>(index));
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
    session.emplace(0, true, false);
    auto& current = *session;
    std::istringstream in(history);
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
    if (index < 0 || !load_review_history(history) || !session->open_review(index)) return 0;
    session->deepen_review(true);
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

EMSCRIPTEN_KEEPALIVE int overview_decision(int index) {
    if (!open_review(index)) return 0;
    session->deepen_review(false, true);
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
    constexpr double review_gap = 0.12;
    std::ostringstream out;
    out << "{\"state\":";
    write_state(out, current, &turn);
    out << ",\"count\":" << current.replay_size << ",\"decisions\":";
    write_array(out, current.decision_turns, [&](std::size_t index) { out << index; });
    out << ",\"depth\":" << turn.depth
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
        const double gap = turn.scores.front().score - option.score;
        if (chosen) played_gap = gap;
        const bool weaker = enough_depth && gap >= review_gap;
        out << "{\"action\":";
        write_action(out, chosen ? played : option.action);
        out << ",\"played\":" << (chosen ? "true" : "false")
            << ",\"weaker\":" << (weaker ? "true" : "false") << '}';
    });
    if (turn.scores.size() > 1) {
        const char* judgment = "uncertain";
        if (played_gap && enough_depth) {
            if (*played_gap < 1e-9) judgment = "best";
            else if (*played_gap < review_gap) judgment = "reasonable";
            else if (turn.settled || turn.depth >= 11) judgment = *played_gap >= 0.25 ? "blunder" : "mistake";
        }
        out << ",\"judgment\":{\"result\":\"" << judgment << "\",\"gap\":" << played_gap.value_or(0) << '}';
    }
    out << '}';
    response = out.str();
    return response.c_str();
}

}  // extern "C"
