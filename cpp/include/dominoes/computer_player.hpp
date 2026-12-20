#pragma once

#include "dominoes/hand_candidates.hpp"
#include "dominoes/neural_search.hpp"
#include "dominoes/win_probability.hpp"

namespace dominoes {

enum class Strength { full = 0, fast = 1 };

struct MoveSearchSettings {
    std::size_t breadth = 64;
    bool exact_root_bounds = false;
};

class ComputerPlayer {
public:
    ComputerPlayer(const Game& game, std::mt19937& random, unsigned seed, Strength strength,
                   const NeuralSearch& model, const WinProbability& probabilities,
                   std::ostream* log = nullptr, std::size_t workers = 1, Seat seat = Seat::second,
                   std::optional<std::chrono::milliseconds> non_opening_budget = std::nullopt,
                   MoveSearchSettings move_search = {});

    void start_round();
    bool needs_position_before(const Action& action) const;
    void observe(const TurnResult& result, std::optional<Game> previous = {});
    bool has_pending_move_inference() const { return pending.has_value(); }
    bool needs_inference() const { return has_pending_move_inference() || needs_sampled_inference(); }
    void infer();
    void update_hand_belief();
    void prepare_learned_samples(const std::function<void(std::span<SearchSample>)>& reweight,
                                 bool full_distribution = false, bool require_choice = false);
    bool timed_out() const { return inference_timed_out; }
    Action choose(std::span<const Action> root_actions = {},
                  std::optional<RootPruningCheckpoint> root_pruning = std::nullopt,
                  TimedSearchResult* diagnostic = nullptr,
                  const std::function<void(std::span<const SearchSample>, const TimedSearchResult&)>& audit = {});
    std::chrono::milliseconds move_budget() const;
    SettlementSearchOptions search_options() const;
    std::vector<std::pair<TileMask, double>> hand_weights() const;
    SampledInferenceReport reweight_backlog(std::span<SearchSample> samples,
        std::chrono::steady_clock::time_point deadline) const;

private:
    const Seat human;
    const Seat robot;
    struct SkippedMove {
        Game before;
        Move move;
        TileMask removed_before;
    };

    void clear_lookback();
    void infer_pending();
    bool needs_sampled_inference() const;
    DecisionSamples sample_move_hands();
    void prepare_samples();
    void log_sampled_inference_effect(std::span<const SearchSample> original,
                                      const TimedSearchResult& weighted,
                                      const SettlementSearchOptions& options);

    const Game& game;
    std::mt19937& random;
    std::mt19937 inference_random;
    Strength strength;
    std::optional<std::chrono::milliseconds> non_opening_budget;
    const NeuralSearch& model;
    const WinProbability& probabilities;
    std::array<OrderingPhase, 3> phases;
    std::ostream* log;
    std::size_t workers;
    MoveSearchSettings move_search;
    std::optional<HandCandidates> candidates;
    std::optional<Game> before;
    std::optional<TurnResult> pending;
    std::optional<DecisionSamples> prepared_samples;
    std::vector<SearchSample> original_samples;
    std::vector<SkippedMove> skipped_moves;
    TileMask known_removed = 0;
    int human_draws = 0;
    bool inference_completed = false;
    bool inference_timed_out = false;
};

}  // namespace dominoes
