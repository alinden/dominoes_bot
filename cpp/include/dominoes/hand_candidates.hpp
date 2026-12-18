#pragma once

#include "dominoes/search.hpp"

#include <cstdint>
#include <iosfwd>
#include <random>

namespace dominoes {

struct InferenceReport {
    std::size_t candidates = 0;
    std::size_t good = 0;
    std::size_t bad = 0;
    std::size_t forced = 0;
    bool too_many_hands = false;
    bool timed_out = false;
    bool incomplete = false;
    bool updated = false;
};

struct HandInferenceEvidence {
    std::reference_wrapper<const Game> before;
    Move move;
    TileMask restored_tiles;
};

struct SampledInferenceReport {
    std::size_t moves_checked = 0;
    std::size_t hands_checked = 0;
    std::size_t downweighted = 0;
    bool timed_out = false;
};

struct DecisionSamples {
    std::vector<SearchSample> worlds;
    bool all_hands = false;
    bool all_draw_orders = false;
};

struct InferenceWeightLog {
    std::ostream& output;
    std::size_t remaining = 10;
};

void log_inference(std::ostream& log, const InferenceReport& report);

class HandCandidates {
public:
    // Initialize from a fresh deal before the first tile is played.
    HandCandidates(Seat observer, std::span<const Domino> own_hand, std::size_t opponent_size,
                   bool bayesian = false);

    // The position is immediately after the observed action, within the same round.
    void observe(const Game& position, const TurnResult& result);
    InferenceReport observe_with_inference(
        const Game& before, const Game& after, const TurnResult& result, std::mt19937& random,
        std::chrono::steady_clock::time_point deadline, std::size_t workers,
        const SettlementSearchOptions* neural_options = nullptr, std::size_t neural_hand_limit = 1000,
        InferenceWeightLog* weight_log = nullptr);
    // Score earlier evidence against the current candidates, restoring known removed tiles.
    InferenceReport revisit_move(const Game& before, Move observed, TileMask restored_tiles,
                                 std::mt19937& random, std::chrono::steady_clock::time_point deadline,
                                 std::size_t workers, const SettlementSearchOptions& options, std::size_t hand_limit,
                                 InferenceWeightLog* weight_log = nullptr);
    // Apply pending evidence only to these search worlds. Process newest evidence first.
    SampledInferenceReport reweight_samples(
        std::span<SearchSample> samples, std::span<const HandInferenceEvidence> evidence,
        std::mt19937 random, std::chrono::steady_clock::time_point deadline,
        const SettlementSearchOptions& options) const;
    std::vector<SearchSample> sample(const Game& position, std::size_t count,
                                     std::mt19937& random, bool use_weights = true) const;
    DecisionSamples sample_for_search(const Game& position, std::size_t breadth,
                                      std::mt19937& random, bool use_weights = true) const;
    DecisionSamples sample_reweighted(const Game& position, std::size_t breadth, std::mt19937& random,
        const std::function<void(std::span<SearchSample>)>& reweight) const;
    void log_estimates(std::ostream& log, std::span<const Domino> actual_hand) const;
    std::vector<std::pair<TileMask, double>> hand_weights() const;
    std::size_t feasible_hand_count() const { return hands_.size(); }
    std::vector<std::vector<Domino>> feasible_hands() const;
    bool placement_offers_choice(const Game& before, Move played) const;
    TileMask possible_opponent_tiles() const;
    TileMask possible_boneyard_tiles(const Game& position) const;
    std::optional<Game> compatible_position(const Game& position, TileMask required, TileMask excluded,
                                            std::optional<Domino> next_draw = std::nullopt) const;
    std::vector<std::vector<Domino>> sample_distinct_hands(
        std::span<const Domino> included, std::size_t limit, std::mt19937& random) const;

    static constexpr std::size_t search_samples = 16;

private:
    HandCandidates(Seat observer, bool bayesian) : observer_(observer), bayesian_(bayesian) {}

    struct Candidate {
        TileMask hand;
        double weight = 1.0;
    };

    std::discrete_distribution<std::size_t> weighted_picker() const;
    InferenceReport infer(const Game& before, Move observed, std::mt19937& random,
                          std::chrono::steady_clock::time_point deadline, std::size_t workers,
                          const SettlementSearchOptions* neural_options, std::size_t neural_hand_limit,
                          TileMask restored_tiles, InferenceWeightLog* weight_log);
    Seat observer_;
    bool bayesian_;
    std::vector<Candidate> hands_;
};

}  // namespace dominoes
