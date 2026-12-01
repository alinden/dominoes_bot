#include "dominoes/decision_log.hpp"
#include "dominoes/greedy.hpp"
#include "dominoes/hand_candidates.hpp"
#include "dominoes/neural_search.hpp"
#include "dominoes/win_probability.hpp"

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
enum class Strength { full = 0, fast = 1, easy = 2 };
constexpr int draw = 4;
constexpr int pass = 5;
constexpr const char* directions[]{"left", "right", "up", "down"};
std::optional<NeuralSearch> neural_models;
std::optional<WinProbability> win_probability;

SettlementSearchOptions browser_search_options(std::span<const OrderingPhase> phases) {
    auto options = neural_models.value().options(phases);
    options.round_value = std::cref(win_probability.value());
    return options;
}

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
    std::optional<DecisionSamples> prepared_samples;
    std::vector<SearchSample> original_samples;
    std::vector<SkippedMove> skipped_moves;
    TileMask known_removed = 0;
    int human_draws = 0;
    bool inference_completed = false;
    std::string notice;
    std::string last_turn_notice;
    std::optional<Domino> last_played;
    int turn_draws = 0;
    std::array<int, 2> last_points{};
    std::optional<RoundResult> last_round;
    bool inference_timed_out = false;
    Strength strength;
    bool debug;
    std::ostringstream decision_log;

    Session(unsigned seed, Strength strength, bool debug)
        : random(seed), inference_random(seed ^ 0x9e3779b9U), strength(strength), debug(debug) {
        if (debug) decision_log << "Game seed " << seed << '\n';
    }

    void clear_lookback() {
        skipped_moves.clear();
        known_removed = 0;
    }

    void deal() {
        prepared_samples.reset();
        original_samples.clear();
        last_played.reset();
        last_round.reset();
        inference_timed_out = false;
        inference_completed = false;
        human_draws = 0;
        clear_lookback();
        turn_draws = 0;
        last_points = {};
        auto tiles = Domino::all();
        std::shuffle(tiles.begin(), tiles.end(), random);
        if (!game.deal(tiles)) throw std::logic_error("Engine rejected the deal");
        replay.push_back({game, {}});
        candidates.emplace(robot, game.player(robot).hand, game.player(human).hand.size(), true);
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
        const auto name = [](Seat seat) { return seat == human ? "You" : "Bonefish"; };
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
        prepared_samples.reset();
        original_samples.clear();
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
            for (std::size_t i = 0; i < index; ++i) {
                const auto result = position.apply(round.actions[i]).value();
                belief.observe(position, result);
                if (result.placement) previous_tile = result.placement->tile;
                previous_action = result;
            }
            auto after = position;
            const auto played = after.apply(round.actions[index]).value();
            ReplayTurn turn{std::move(position), played, previous_tile, previous_action, {}, {}};
            if (after_action) {
                if (!played.round) return false;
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
                    turn.worlds = belief.sample_for_search(turn.position, 24, sample_random).worlds;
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
        const auto& model = neural_models.value();
        const auto phases = model.phases();
        const auto options = browser_search_options(phases);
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

    std::chrono::milliseconds move_budget() const {
        return std::chrono::seconds(strength == Strength::full ? 10 : 2);
    }

    void log_sampled_inference_effect(std::span<const SearchSample> original,
                                      const TimedSearchResult& weighted,
                                      const SettlementSearchOptions& options) {
        if (weighted.scores.empty()) return;
        using Clock = std::chrono::steady_clock;
        const auto baseline = search_until(game, robot, weighted.depth, original,
                                           Clock::now() + std::chrono::seconds(2), 1, options);
        if (baseline.depth != weighted.depth) {
            decision_log << "Sampled-hand comparison unavailable at depth " << weighted.depth
                         << " (baseline stopped at depth " << baseline.depth << ").\n";
            return;
        }
        const auto best_before = std::ranges::max_element(baseline.scores, {}, &ScoredAction::score);
        const auto best_after = std::ranges::max_element(weighted.scores, {}, &ScoredAction::score);
        decision_log << "Sampled-hand comparison at depth " << weighted.depth << ": ";
        log_action(decision_log, best_before->action);
        decision_log << " -> ";
        log_action(decision_log, best_after->action);
        decision_log << " (preferred move before -> after)\n";
        for (std::size_t i = 0; i < weighted.scores.size(); ++i) {
            log_action(decision_log, weighted.scores[i].action);
            decision_log << "  win chance " << (1.0 + baseline.scores[i].score) * 50.0
                         << "% -> " << (1.0 + weighted.scores[i].score) * 50.0 << "%\n";
        }
    }

    bool needs_sampled_inference() const {
        return candidates && !skipped_moves.empty() && game.phase() == Phase::playing &&
               game.active_seat() == robot && !prepared_samples;
    }

    DecisionSamples sample_move_hands() {
        const std::size_t breadth = strength == Strength::easy ? 16 : 64;
        return candidates->sample_for_search(game, breadth, random);
    }

    void prepare_samples() {
        auto& samples = prepared_samples.emplace(sample_move_hands());
        if (samples.worlds.empty()) return;
        const auto phases = neural_models.value().phases();
        const auto options = browser_search_options(phases);
        if (debug) original_samples = samples.worlds;
        const auto start = std::chrono::steady_clock::now();
        std::vector<HandInferenceEvidence> evidence;
        evidence.reserve(skipped_moves.size());
        for (auto earlier = skipped_moves.rbegin(); earlier != skipped_moves.rend(); ++earlier) {
            evidence.push_back({std::cref(earlier->before), earlier->move,
                                known_removed & ~earlier->removed_before});
        }
        const auto report = candidates->reweight_samples(
            samples.worlds, evidence, inference_random, start + std::chrono::seconds(2), options);
        if (debug) {
            decision_log << "Sampled-hand inference: " << report.moves_checked << '/' << evidence.size()
                         << " backlog moves checked; " << report.downweighted << '/' << report.hands_checked
                         << " distinct hands downweighted"
                         << (report.timed_out ? " (deadline reached)" : "")
                         << " | " << std::chrono::duration<double>(
                             std::chrono::steady_clock::now() - start).count() << " s\n";
            if (report.downweighted == 0) original_samples.clear();
            std::vector<TileMask> shown;
            for (std::size_t i = 0; i < original_samples.size() && shown.size() < 5; ++i) {
                const auto& sample = samples.worlds[i];
                const double multiplier = sample.weight / original_samples[i].weight;
                if (multiplier >= 1.0) continue;
                TileMask hand = 0;
                for (auto tile : sample.opponent_hand) hand |= tile_bit(tile);
                if (std::ranges::find(shown, hand) != shown.end()) continue;
                shown.push_back(hand);
                decision_log << "Sampled hand:";
                for (auto tile : sample.opponent_hand) {
                    decision_log << " [" << tile.high() << ',' << tile.low() << ']';
                }
                decision_log << " | weight multiplier x" << multiplier << '\n';
            }
        }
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
            const auto deadline = std::chrono::steady_clock::now() + move_budget();
            auto samples = prepared_samples ? std::move(*prepared_samples) : sample_move_hands();
            if (!samples.worlds.empty()) {
                const auto& model = neural_models.value();
                const auto phases = model.phases();
                const auto options = browser_search_options(phases);
                const int full_depth = NeuralSearch::max_depth(game, 17);
                const int max_depth = strength == Strength::full ? full_depth
                    : std::min(strength == Strength::easy ? 2 : 9, full_depth);
                auto search = search_until(game, robot, max_depth, samples.worlds, deadline, 1, options);
                const auto best = std::ranges::max_element(search.scores, {}, &ScoredAction::score);
                const std::optional<Action> chosen = best == search.scores.end()
                    ? std::nullopt : std::optional<Action>(best->action);
                if (debug) {
                    if (!original_samples.empty()) log_sampled_inference_effect(original_samples, search, options);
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
        const auto deadline = start + std::chrono::seconds(strength == Strength::full ? 10 : 2);
        const auto& model = neural_models.value();
        const auto phases = model.phases();
        const auto options = browser_search_options(phases);
        constexpr std::size_t hand_limit = 1000;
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

    int advance() {
        if (pending || needs_sampled_inference()) {
            if (pending) infer_pending();
            if (needs_sampled_inference()) prepare_samples();
        } else if (game.phase() == Phase::awaiting_deal) {
            deal();
        } else if (game.phase() == Phase::awaiting_highest_double) {
            apply(PlayHighestDouble{});
        } else if (game.phase() == Phase::playing && game.active_seat() == robot) {
            const auto chosen = choose();
            int minimum_ms = 0;
            if (strength != Strength::easy && !std::holds_alternative<Pass>(chosen)) {
                const bool forced_placement_after_draw = turn_draws > 0 && std::holds_alternative<Move>(chosen)
                    && (game.board().shape() == BoardShape::spinner_only || game.legal_moves().size() == 1);
                minimum_ms = std::holds_alternative<Draw>(chosen) || forced_placement_after_draw
                    ? 450 : static_cast<int>(move_budget().count());
            }
            if (debug) {
                decision_log << "Chosen: ";
                log_action(decision_log, chosen);
                decision_log << '\n';
            }
            apply(chosen);
            if (last_round && last_round->reason == RoundEnd::dominoes) return 0;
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

}  // namespace

extern "C" {

EMSCRIPTEN_KEEPALIVE int load_neural_models(const char* opening_weights, const char* midgame_weights,
                                           const char* late_weights, const char* probability_table) {
    try {
        std::istringstream opening(opening_weights);
        std::istringstream midgame(midgame_weights);
        std::istringstream late(late_weights);
        NeuralSearch models{ValueOrder(opening), ValueOrder(midgame), ValueOrder(late)};
        std::istringstream table(probability_table);
        WinProbability probabilities(table);
        session.reset();
        neural_models.emplace(std::move(models));
        win_probability.emplace(std::move(probabilities));
        return 1;
    } catch (const std::exception&) {
        return 0;
    }
}

EMSCRIPTEN_KEEPALIVE void start_game(unsigned seed, int strength, int debug) {
    session.emplace(seed, static_cast<Strength>(strength), debug != 0);
    session->deal();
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
    if (current.pending || current.game.active_seat() != human) return 0;
    if (direction == draw) return current.apply(Draw{});
    if (direction == pass) return current.apply(Pass{});
    if (tile < 0 || tile >= static_cast<int>(Domino::tile_count) || direction < 0 || direction >= draw) return 0;
    return current.apply(Move{Domino::all()[tile], static_cast<Direction>(direction)});
}

static void write_state(std::ostream& out, const Session& current, const Session::ReplayTurn* review) {
    const auto& game = review ? review->position : current.game;
    const auto& board = game.board();
    const bool round_ended = review ? review->round_end_frame : current.last_round.has_value();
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
    out << "{\"phase\":" << static_cast<int>(game.phase())
        << ",\"active\":" << seat_id(game.active_seat())
        << ",\"winner\":" << seat_id(game.winner())
        << ",\"pendingInference\":" << (!review && (current.pending || current.needs_sampled_inference()) ? "true" : "false")
        << ",\"inferenceTimedOut\":" << (current.inference_timed_out ? "true" : "false")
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
    session.emplace(0, Strength::fast, false);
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
    constexpr double mistake_gap = 0.06;
    constexpr double blunder_gap = 0.125;
    const auto win_chance = [](double score) { return std::clamp((score + 1.0) / 2.0, 0.0, 1.0); };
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
