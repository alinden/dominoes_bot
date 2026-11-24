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
    struct SkippedMove {
        Game before;
        Move move;
        TileMask removed_before;
    };

    Game game;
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
        const auto result = game.apply(action);
        if (!result) {
            before.reset();
            return false;
        }
        announce(*result);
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

EMSCRIPTEN_KEEPALIVE const char* game_state() {
    const auto& current = session.value();
    const auto& game = current.game;
    const auto& board = game.board();
    std::ostringstream out;
    out << "{\"phase\":" << static_cast<int>(game.phase())
        << ",\"active\":" << seat_id(game.active_seat())
        << ",\"winner\":" << seat_id(game.winner())
        << ",\"pendingInference\":" << (current.pending ? "true" : "false")
        << ",\"inferenceTimedOut\":" << (current.inference_timed_out ? "true" : "false")
        << ",\"roundEnded\":" << (current.round_ended ? "true" : "false")
        << ",\"notice\":\"" << current.notice << "\""
        << ",\"humanScore\":" << game.player(human).score
        << ",\"botScore\":" << game.player(robot).score
        << ",\"humanPoints\":" << current.last_points[static_cast<int>(human)]
        << ",\"botPoints\":" << current.last_points[static_cast<int>(robot)] << ",\"humanHand\":";
    write_array(out, game.player(human).hand, [&](Domino tile) { out << tile.id(); });
    out << ",\"botHand\":";
    write_array(out, game.player(robot).hand, [&](Domino tile) {
        out << (current.round_ended ? static_cast<int>(tile.id()) : -1);
    });
    out << ",\"boneyard\":" << game.boneyard().size()
        << ",\"lastPlayed\":" << (current.last_played ? static_cast<int>(current.last_played->id()) : -1)
        << ",\"spinner\":" << (board.spinner() ? static_cast<int>(board.spinner()->tile().id()) : -1)
        << ",\"chains\":[";
    for (int i = 0; i < draw; ++i) {
        if (i) out << ',';
        write_array(out, board.chain(static_cast<Direction>(i)), [&](const auto& tile) {
            out << '[' << tile.exposed_pip() << ',' << tile.reversed().exposed_pip() << ']';
        });
    }
    out << "],\"actions\":";
    const bool human_turn = game.active_seat() == human && !current.pending;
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
    response = out.str();
    return response.c_str();
}

}  // extern "C"
