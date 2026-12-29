#include "dominoes/computer_player.hpp"

#include "dominoes/decision_log.hpp"
#include "dominoes/greedy.hpp"

#include <algorithm>
#include <ostream>

namespace dominoes {

ComputerPlayer::ComputerPlayer(const Game& game, std::mt19937& random, unsigned seed, Strength strength,
                               const NeuralSearch& model, const WinProbability& probabilities,
                               std::ostream* log, std::size_t workers, Seat seat,
                               std::optional<std::chrono::milliseconds> non_opening_budget,
                               MoveSearchSettings move_search)
    : human(seat == Seat::first ? Seat::second : Seat::first), robot(seat),
      game(game), random(random), inference_random(seed ^ 0x9e3779b9U), strength(strength),
      non_opening_budget(non_opening_budget), model(model), probabilities(probabilities), phases(model.phases()), log(log), workers(workers),
      move_search(move_search) {}

SettlementSearchOptions ComputerPlayer::search_options() const {
    auto options = model.options(phases);
    options.round_value = std::cref(probabilities);
    return options;
}

void ComputerPlayer::clear_lookback() {
    skipped_moves.clear();
    known_removed = 0;
}

void ComputerPlayer::start_round() {
    before.reset();
    pending.reset();
    prepared_samples.reset();
    original_samples.clear();
    inference_timed_out = false;
    inference_completed = false;
    human_draws = 0;
    clear_lookback();
    candidates.emplace(robot, game.player(robot).hand, game.player(human).hand.size(), true);
}

bool ComputerPlayer::needs_position_before(const Action& action) const {
    return candidates && game.active_seat() == human && std::holds_alternative<Move>(action);
}

void ComputerPlayer::observe(const TurnResult& result, std::optional<Game> previous) {
    prepared_samples.reset();
    original_samples.clear();
    inference_timed_out = false;
    if (!candidates) return;
    if (result.actor == human) {
        if (std::holds_alternative<Draw>(result.action) && ++human_draws == 2) clear_lookback();
        if (std::holds_alternative<Pass>(result.action) && human_draws > 0) {
            clear_lookback();
            human_draws = 0;
        }
    }
    if (previous && !result.round) {
        before = std::move(previous);
        pending = result;
    } else {
        candidates->observe(game, result);
    }
}

void ComputerPlayer::infer() {
    update_hand_belief();
    if (needs_sampled_inference()) prepare_samples();
}

void ComputerPlayer::update_hand_belief() {
    if (pending) infer_pending();
}

void ComputerPlayer::prepare_learned_samples(
    const std::function<void(std::span<SearchSample>)>& reweight, bool full_distribution,
    bool require_choice) {
    const auto placement = require_choice && pending ? pending->placement : std::nullopt;
    const auto previous = placement ? before : std::nullopt;
    update_hand_belief();
    if (!candidates || game.active_seat() != robot) return;
    if (require_choice && (!previous || !candidates->placement_offers_choice(*previous, *placement))) {
        if (needs_sampled_inference()) prepare_samples();
        return;
    }
    auto samples = full_distribution
        ? candidates->sample_reweighted(game, move_search.breadth, random, reweight)
        : candidates->sample_for_search(game, move_search.breadth, random, false);
    if (samples.worlds.empty()) return;
    if (!full_distribution) reweight(samples.worlds);
    prepared_samples = std::move(samples);
}

std::chrono::milliseconds ComputerPlayer::move_budget() const {
    const bool opening = game.board().size() == 0;
    if (!opening && non_opening_budget) return *non_opening_budget;
    // Keep the wider Standard Bonefish search budget for early replies.
    if (!opening && strength == Strength::fast && move_search.exact_root_bounds) {
        const auto tiles = game.board().size();
        if (tiles <= 2) return std::chrono::seconds(4);
        if (tiles <= 4) return std::chrono::seconds(3);
    }
    if (strength == Strength::full) return std::chrono::seconds(opening ? 30 : 10);
    return std::chrono::seconds(opening ? 10 : 2);
}

void ComputerPlayer::log_sampled_inference_effect(std::span<const SearchSample> original,
                                  const TimedSearchResult& weighted,
                                  const SettlementSearchOptions& options) {
    if (weighted.scores.empty()) return;
    auto& decision_log = *log;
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

bool ComputerPlayer::needs_sampled_inference() const {
    return candidates && !skipped_moves.empty() && game.phase() == Phase::playing &&
           game.active_seat() == robot && !prepared_samples;
}

DecisionSamples ComputerPlayer::sample_move_hands() {
    return candidates->sample_for_search(game, move_search.breadth, random);
}

std::vector<std::pair<TileMask, double>> ComputerPlayer::hand_weights() const {
    return candidates ? candidates->hand_weights() : std::vector<std::pair<TileMask, double>>{};
}

SampledInferenceReport ComputerPlayer::reweight_backlog(
    std::span<SearchSample> samples, std::chrono::steady_clock::time_point deadline) const {
    if (!candidates || skipped_moves.empty()) return {};
    std::vector<HandInferenceEvidence> evidence;
    evidence.reserve(skipped_moves.size());
    for (auto earlier = skipped_moves.rbegin(); earlier != skipped_moves.rend(); ++earlier) {
        evidence.push_back({std::cref(earlier->before), earlier->move,
                            known_removed & ~earlier->removed_before});
    }
    return candidates->reweight_samples(samples, evidence, inference_random, deadline, search_options());
}

void ComputerPlayer::prepare_samples() {
    auto& samples = prepared_samples.emplace(sample_move_hands());
    if (samples.worlds.empty()) return;
    if (log) original_samples = samples.worlds;
    const auto start = std::chrono::steady_clock::now();
    const auto report = reweight_backlog(samples.worlds, start + std::chrono::seconds(2));
    if (log) {
        auto& decision_log = *log;
        decision_log << "Sampled-hand inference: " << report.moves_checked << '/' << skipped_moves.size()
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

Action ComputerPlayer::choose(std::span<const Action> root_actions,
                              std::optional<RootPruningCheckpoint> root_pruning,
                              TimedSearchResult* diagnostic,
                              const std::function<void(std::span<const SearchSample>, const TimedSearchResult&)>& audit) {
    if (log) {
        auto& decision_log = *log;
        decision_log << "Bonefish turn | " << game.board().size() << " tiles placed | You "
                     << game.player(human).score << " / Bonefish " << game.player(robot).score << '\n';
        if (candidates) candidates->log_estimates(decision_log, game.player(human).hand);
    }
    if (candidates) {
        const auto legal = game.legal_actions();
        if (legal.size() == 1) return legal.front();
        using Clock = std::chrono::steady_clock;
        const auto deadline = Clock::now() + move_budget();
        const auto sample_seed = random;
        auto samples = prepared_samples ? std::move(*prepared_samples) : sample_move_hands();
        if (!samples.worlds.empty()) {
            auto options = search_options();
            options.exact_root_bounds = move_search.exact_root_bounds;
            auto search = search_until(game, robot, settlement_depth(game), samples.worlds, deadline, workers, options, {}, root_actions, root_pruning);
            if (strength == Strength::full && !prepared_samples && root_actions.empty() && !root_pruning) {
                // Refine the hidden-world average after the initial worlds settle.
                // Keep the smaller completed result if the wider pass runs out of time.
                for (std::size_t breadth = 128; breadth <= 1024 && search.reached_round_end &&
                     !(samples.all_hands && samples.all_draw_orders) && Clock::now() < deadline; breadth *= 2) {
                    auto sample_random = sample_seed;
                    auto wider = candidates->sample_for_search(game, breadth, sample_random);
                    if (wider.worlds.size() <= samples.worlds.size()) continue;
                    auto refined = search_to_round_end(game, robot, wider.worlds, deadline, workers, options);
                    if (refined.timed_out || !refined.reached_round_end || refined.scores.empty()) break;
                    samples = std::move(wider);
                    search = std::move(refined);
                }
            }
            const auto best = std::ranges::max_element(search.scores, {}, &ScoredAction::score);
            const std::optional<Action> chosen = best == search.scores.end()
                ? std::nullopt : std::optional<Action>(best->action);
            if (log) {
                auto& decision_log = *log;
                if (!original_samples.empty()) log_sampled_inference_effect(original_samples, search, options);
                if (search.timed_out) decision_log << "Move search timed out.\n";
                if (search.reached_round_end) decision_log << "Search reached round settlement.\n";
                if (!search.scores.empty()) log_search_scores(decision_log, search.depth, samples, search.scores);
            }
            if (audit) audit(samples.worlds, search);
            if (diagnostic) *diagnostic = std::move(search);
            if (chosen) return *chosen;
        }
    }
    return choose_greedy_action(game, random).value();
}

void ComputerPlayer::infer_pending() {
    const auto start = std::chrono::steady_clock::now();
    const auto deadline = start + std::chrono::seconds(strength == Strength::full ? 10 : 2);
    const auto options = search_options();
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
    std::optional<InferenceWeightLog> weight_log;
    if (log) weight_log.emplace(*log);
    if (log) {
        auto& decision_log = *log;
        decision_log << "Inference after ";
        log_action(decision_log, move);
        decision_log << " | " << before->board().size() << " tiles placed\n";
    }
    const auto report = candidates->observe_with_inference(
        *before, game, *pending, inference_random, deadline, workers, &options, hand_limit,
        weight_log ? &*weight_log : nullptr);
    if (log) {
        auto& decision_log = *log;
        if (report.candidates < 2) decision_log << report.candidates << " feasible hands. No reweighting needed.\n";
        else log_inference(decision_log, report);
    }
    inference_timed_out = report.timed_out;
    if (inference_completed && complete(report)) {
        while (!skipped_moves.empty()) {
            const auto& earlier = skipped_moves.back();
            if (log) {
                auto& decision_log = *log;
                decision_log << "Look-back revisited ";
                log_action(decision_log, earlier.move);
                decision_log << " | " << earlier.before.board().size() << " tiles placed\n";
            }
            const auto revisit = candidates->revisit_move(
                earlier.before, earlier.move, known_removed & ~earlier.removed_before,
                inference_random, deadline, workers, options, hand_limit, weight_log ? &*weight_log : nullptr);
            if (log) log_inference(*log, revisit);
            if (!complete(revisit)) {
                inference_timed_out = revisit.timed_out;
                break;
            }
            skipped_moves.pop_back();
        }
    }
    if (log) {
        auto& decision_log = *log;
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

}  // namespace dominoes
