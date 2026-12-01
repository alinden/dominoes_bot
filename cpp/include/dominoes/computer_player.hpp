#pragma once

#include "dominoes/hand_candidates.hpp"
#include "dominoes/neural_search.hpp"
#include "dominoes/win_probability.hpp"

namespace dominoes {

enum class Strength { full = 0, fast = 1, easy = 2 };

class ComputerPlayer {
public:
    ComputerPlayer(const Game& game, std::mt19937& random, unsigned seed, Strength strength,
                   const NeuralSearch& model, const WinProbability& probabilities,
                   std::ostream* log = nullptr, std::size_t workers = 1);

    void start_round();
    bool needs_position_before(const Action& action) const;
    void observe(const TurnResult& result, std::optional<Game> previous = {});
    bool has_pending_move_inference() const { return pending.has_value(); }
    bool needs_inference() const { return has_pending_move_inference() || needs_sampled_inference(); }
    void infer();
    bool timed_out() const { return inference_timed_out; }
    Action choose();
    std::chrono::milliseconds move_budget() const;
    SettlementSearchOptions search_options() const;

private:
    static constexpr Seat human = Seat::first;
    static constexpr Seat robot = Seat::second;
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
    const NeuralSearch& model;
    const WinProbability& probabilities;
    std::array<OrderingPhase, 3> phases;
    std::ostream* log;
    std::size_t workers;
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
