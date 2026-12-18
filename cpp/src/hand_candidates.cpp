#include "dominoes/hand_candidates.hpp"

#include <algorithm>
#include <bit>
#include <cmath>
#include <iomanip>
#include <ostream>
#include <sstream>
#include <stdexcept>
#include <unordered_map>

namespace dominoes {
namespace {

using Mask = std::uint32_t;
constexpr Mask all_tiles = (Mask{1} << Domino::tile_count) - 1;
constexpr double neural_gap_threshold = 0.08;

double neural_hand_multiplier(double gap) {
    if (gap <= neural_gap_threshold) return 1.0;
    constexpr double half_weight_gap = 0.14;
    if (gap < half_weight_gap) {
        return std::lerp(1.0, 0.50, (gap - neural_gap_threshold) / (half_weight_gap - neural_gap_threshold));
    }
    if (gap < 0.30) return std::lerp(0.50, 0.25, (gap - half_weight_gap) / (0.30 - half_weight_gap));
    if (gap < 0.60) return std::lerp(0.25, 0.10, (gap - 0.30) / (0.60 - 0.30));
    return 0.10;
}

Mask bit(Domino tile) {
    return Mask{1} << tile.id();
}

Mask mask(std::span<const Domino> tiles) {
    Mask result = 0;
    for (auto tile : tiles) {
        result |= bit(tile);
    }
    return result;
}

void enumerate(Mask available, std::size_t count, Mask selected, std::vector<Mask>& hands) {
    if (count == 0) {
        hands.push_back(selected);
        return;
    }
    while (static_cast<std::size_t>(std::popcount(available)) >= count) {
        const Mask first = Mask{1} << std::countr_zero(available);
        available ^= first;
        enumerate(available, count - 1, selected | first, hands);
    }
}

Mask unknown_tiles(const Game& position, Seat observer) {
    Mask unknown = all_tiles & ~mask(position.player(observer).hand);
    for (auto tile : Domino::all()) {
        if (position.board().contains(tile)) {
            unknown &= ~bit(tile);
        }
    }
    return unknown;
}

std::vector<Domino> tiles_from(Mask tiles) {
    std::vector<Domino> result;
    result.reserve(std::popcount(tiles));
    while (tiles != 0) {
        result.push_back(Domino::all()[std::countr_zero(tiles)]);
        tiles &= tiles - 1;
    }
    return result;
}

}  // namespace

HandCandidates::HandCandidates(Seat observer, std::span<const Domino> own_hand,
                               std::size_t opponent_size, bool bayesian)
    : HandCandidates(observer, bayesian) {
    std::vector<Mask> possible;
    enumerate(all_tiles & ~mask(own_hand), opponent_size, 0, possible);
    hands_.reserve(possible.size());
    for (auto hand : possible) hands_.push_back({hand});
}

void HandCandidates::observe(const Game& position, const TurnResult& result) {
    if (!result.actor || result.round) {
        return;
    }
    const bool own_action = result.actor == observer_;
    if (result.placement) {
        const auto tile = result.placement->tile;
        if (std::holds_alternative<PlayHighestDouble>(result.action)) {
            Mask higher_doubles = 0;
            for (int pip = tile.high() + 1; pip <= Domino::max_pip; ++pip) {
                higher_doubles |= bit(Domino(pip, pip));
            }
            std::erase_if(hands_, [higher_doubles](const Candidate& candidate) {
                return candidate.hand & higher_doubles;
            });
        }
        if (!own_action) {
            std::erase_if(hands_, [tile](const Candidate& candidate) {
                return !(candidate.hand & bit(tile));
            });
            for (auto& candidate : hands_) {
                candidate.hand &= ~bit(tile);
            }
        }
        return;
    }

    if (own_action) {
        if (std::holds_alternative<Draw>(result.action)) {
            const Mask drawn = bit(position.player(observer_).hand.front());
            std::erase_if(hands_, [drawn](const Candidate& candidate) { return candidate.hand & drawn; });
        }
        return;
    }

    const bool is_draw = std::holds_alternative<Draw>(result.action);
    const Mask playable = is_draw ? mask(result.pre_draw_playable_tiles)
                                  : mask(position.playable_tiles());
    std::erase_if(hands_, [playable](const Candidate& candidate) { return candidate.hand & playable; });
    if (is_draw) {
        const Mask unknown = unknown_tiles(position, observer_);
        std::vector<Candidate> expanded;
        for (const auto& candidate : hands_) {
            for (Mask choices = unknown & ~candidate.hand; choices != 0; choices &= choices - 1) {
                expanded.push_back({candidate.hand | (Mask{1} << std::countr_zero(choices)),
                                    candidate.weight});
            }
        }
        std::ranges::sort(expanded, {}, &Candidate::hand);
        std::size_t unique = 0;
        for (const auto candidate : expanded) {
            if (unique == 0 || expanded[unique - 1].hand != candidate.hand) {
                expanded[unique++] = candidate;
            } else if (bayesian_) {
                // Each compatible pre-draw hand has the same number of possible drawn tiles.
                expanded[unique - 1].weight += candidate.weight;
            }
        }
        expanded.resize(unique);
        hands_ = std::move(expanded);
    }
}

std::discrete_distribution<std::size_t> HandCandidates::weighted_picker() const {
    std::vector<double> weights;
    weights.reserve(hands_.size());
    for (const auto& candidate : hands_) weights.push_back(candidate.weight);
    return {weights.begin(), weights.end()};
}

bool HandCandidates::placement_offers_choice(const Game& before, Move played) const {
    if (hands_.size() <= 1) return false;
    const auto observed = before.canonical_move(played);
    const auto possible = possible_opponent_tiles() | tile_bit(played.tile);
    const auto playable = before.board().playable_masks();
    for (std::size_t i = 0; i < playable.size(); ++i) {
        const auto direction = static_cast<Direction>(i);
        const auto eligible = possible & playable[i];
        for (auto tile : Domino::all()) {
            if ((eligible & tile_bit(tile)) && before.canonical_move({tile, direction}) != observed) {
                return true;
            }
        }
    }
    return false;
}

TileMask HandCandidates::possible_opponent_tiles() const {
    TileMask possible = 0;
    for (const auto& candidate : hands_) possible |= candidate.hand;
    return possible;
}

TileMask HandCandidates::possible_boneyard_tiles(const Game& position) const {
    TileMask always_held = all_tiles;
    for (const auto& candidate : hands_) always_held &= candidate.hand;
    return unknown_tiles(position, observer_) & ~always_held;
}

std::optional<Game> HandCandidates::compatible_position(
    const Game& position, TileMask required, TileMask excluded, std::optional<Domino> next_draw) const {
    const Mask unknown = unknown_tiles(position, observer_);
    if (next_draw) {
        const auto drawn = bit(*next_draw);
        if (!(unknown & drawn)) return std::nullopt;
        excluded |= drawn;
    }
    const auto found = std::ranges::find_if(hands_, [&](const Candidate& candidate) {
        return (candidate.hand & required) == required && !(candidate.hand & excluded);
    });
    if (found == hands_.end()) return std::nullopt;
    auto boneyard = tiles_from(unknown & ~found->hand);
    if (next_draw) std::iter_swap(boneyard.begin(), std::ranges::find(boneyard, *next_draw));
    return position.with_hidden_tiles(observer_, tiles_from(found->hand), boneyard);
}

void HandCandidates::log_estimates(std::ostream& log, std::span<const Domino> actual_hand) const {
    log << "Opponent hand estimates:\n";
    if (hands_.empty()) {
        log << "No possible hands\n\n";
        return;
    }

    const auto higher_rank = [](const Candidate& first, const Candidate& second) {
        if (first.weight != second.weight) return first.weight > second.weight;
        return first.hand < second.hand;
    };
    const auto actual = std::ranges::find(hands_, mask(actual_hand), &Candidate::hand);
    double total_weight = 0.0;
    std::size_t actual_rank = actual == hands_.end() ? 0 : 1;
    for (const auto& candidate : hands_) {
        total_weight += candidate.weight;
        if (actual != hands_.end() && higher_rank(candidate, *actual)) ++actual_rank;
    }

    std::ostringstream summary;
    const auto print_tile = [&](Domino tile) { summary << '[' << tile.high() << ',' << tile.low() << ']'; };
    const auto print_probability = [&](double probability) { summary << 100.0 * probability << '%'; };
    const auto print_hand = [&](std::span<const Domino> tiles) {
        bool first = true;
        for (auto tile : tiles) {
            if (!first) summary << ' ';
            print_tile(tile);
            first = false;
        }
    };
    const auto print_ranked_hands = [&](const char* heading, auto compare) {
        std::array<Candidate, 5> ranked{};
        const auto end = std::partial_sort_copy(hands_.begin(), hands_.end(), ranked.begin(), ranked.end(), compare);
        summary << "\n" << heading << "\n";
        for (auto candidate = ranked.begin(); candidate != end; ++candidate) {
            summary << "  ";
            print_probability(candidate->weight / total_weight);
            summary << "  ";
            print_hand(tiles_from(candidate->hand));
            summary << '\n';
        }
    };

    const double uniform = 1.0 / hands_.size();
    summary << std::fixed << std::setprecision(3) << hands_.size()
            << " possible hands\nUniform hand probability: ";
    print_probability(uniform);
    summary << '\n';
    print_ranked_hands("Most likely hands:", higher_rank);
    print_ranked_hands("Least likely hands:", [&](const Candidate& first, const Candidate& second) {
        return higher_rank(second, first);
    });

    const double probability = actual == hands_.end() ? 0.0 : actual->weight / total_weight;
    summary << "\nActual hand:\n  ";
    print_hand(actual_hand);
    summary << "\n  Probability: ";
    print_probability(probability);
    summary << "\n  Relative to uniform: " << std::setprecision(2) << probability / uniform
            << "x\n  Rank: " << actual_rank << " / " << hands_.size() << "\n\n";
    log << summary.str();
}

std::vector<std::pair<TileMask, double>> HandCandidates::hand_weights() const {
    std::vector<std::pair<TileMask, double>> weights;
    weights.reserve(hands_.size());
    for (const auto& candidate : hands_) weights.emplace_back(candidate.hand, candidate.weight);
    return weights;
}

std::vector<std::vector<Domino>> HandCandidates::feasible_hands() const {
    std::vector<std::vector<Domino>> result;
    result.reserve(hands_.size());
    for (const auto& candidate : hands_) result.push_back(tiles_from(candidate.hand));
    return result;
}

std::vector<std::vector<Domino>> HandCandidates::sample_distinct_hands(
    std::span<const Domino> included, std::size_t limit, std::mt19937& random) const {
    if (limit == 0) return {};
    const auto actual = std::ranges::find(hands_, mask(included), &Candidate::hand);
    if (actual == hands_.end()) throw std::logic_error("Hard constraints excluded the dealt hand");
    std::vector<std::size_t> indices{static_cast<std::size_t>(actual - hands_.begin())};
    const auto wanted = std::min(limit, hands_.size());
    std::uniform_int_distribution<std::size_t> pick(0, hands_.size() - 1);
    if (wanted == hands_.size()) {
        for (std::size_t i = 0; i < hands_.size(); ++i) {
            if (i != indices.front()) indices.push_back(i);
        }
    } else {
        while (indices.size() < wanted) {
            const auto next = pick(random);
            if (std::ranges::find(indices, next) == indices.end()) indices.push_back(next);
        }
    }
    std::vector<std::vector<Domino>> selected;
    for (auto index : indices) selected.push_back(tiles_from(hands_[index].hand));
    return selected;
}

std::vector<SearchSample> HandCandidates::sample(const Game& position, std::size_t count,
                                                 std::mt19937& random, bool use_weights) const {
    if (hands_.empty()) {
        return {};
    }
    const Mask unknown = unknown_tiles(position, observer_);
    std::uniform_int_distribution<std::size_t> pick(0, hands_.size() - 1);
    const bool weighted_sampling = bayesian_ && use_weights;
    auto weighted = weighted_sampling ? weighted_picker() : std::discrete_distribution<std::size_t>{};
    std::vector<SearchSample> result;
    result.reserve(count);
    while (result.size() < count) {
        const Mask hand = hands_[weighted_sampling ? weighted(random) : pick(random)].hand;
        auto draw_order = tiles_from(unknown & ~hand);
        std::shuffle(draw_order.begin(), draw_order.end(), random);
        result.push_back({tiles_from(hand), std::move(draw_order), 1.0});
    }
    return result;
}

InferenceReport HandCandidates::observe_with_inference(
    const Game& before, const Game& after, const TurnResult& result, std::mt19937& random,
    std::chrono::steady_clock::time_point deadline, std::size_t workers,
    const SettlementSearchOptions* neural_options, std::size_t neural_hand_limit, InferenceWeightLog* weight_log) {
    observe(after, result);
    if (bayesian_ && !result.round && result.actor && result.actor != observer_) {
        if (const auto* move = std::get_if<Move>(&result.action)) {
            return infer(before, *move, random, deadline, workers, neural_options, neural_hand_limit, 0, weight_log);
        }
    }
    return {};
}

InferenceReport HandCandidates::revisit_move(
    const Game& before, Move observed, TileMask restored_tiles, std::mt19937& random,
    std::chrono::steady_clock::time_point deadline, std::size_t workers,
    const SettlementSearchOptions& options, std::size_t hand_limit, InferenceWeightLog* weight_log) {
    if (!bayesian_) return {};
    return infer(before, observed, random, deadline, workers, &options, hand_limit, restored_tiles, weight_log);
}

InferenceReport HandCandidates::infer(const Game& before, Move observed, std::mt19937& random,
                                    std::chrono::steady_clock::time_point deadline, std::size_t workers,
                                    const SettlementSearchOptions* neural_options, std::size_t neural_hand_limit,
                                    TileMask restored_tiles, InferenceWeightLog* weight_log) {
    const Seat opponent = observer_ == Seat::first ? Seat::second : Seat::first;
    InferenceReport report;
    report.candidates = hands_.size();
    if (hands_.size() < 2 || before.active_seat() != opponent) return report;

    const std::size_t hand_limit = neural_options ? neural_hand_limit : 300;
    if (hands_.size() > hand_limit) {
        report.too_many_hands = true;
        return report;
    }
    const std::size_t breadth = neural_options ? 4 : 10;
    const double gap_threshold = neural_options ? neural_gap_threshold : 0.025;
    const auto original_unknown = unknown_tiles(before, observer_);
    const auto own_size = before.player(observer_).hand.size();
    const auto canonical = before.canonical_move(observed);
    std::vector<std::pair<std::size_t, double>> penalties;

    for (std::size_t index = 0; index < hands_.size(); ++index) {
        if (std::chrono::steady_clock::now() >= deadline) {
            report.timed_out = true;
            return report;
        }
        const auto remaining = hands_[index].hand;
        const auto full_hand = remaining | restored_tiles | bit(observed.tile);
        auto hypothetical = before.with_hidden_tiles(observer_, tiles_from(full_hand),
                                                      tiles_from(original_unknown & ~full_hand)).value();
        if (hypothetical.legal_actions().size() == 1) {
            ++report.forced;
            continue;
        }

        // Model the opponent's viewpoint. Only our hand size is known to this search.
        auto unknown = tiles_from(unknown_tiles(hypothetical, opponent));
        std::vector<SearchSample> worlds;
        worlds.reserve(breadth);
        const auto sample_worlds = [&] {
            worlds.clear();
            for (std::size_t i = 0; i < breadth; ++i) {
                std::shuffle(unknown.begin(), unknown.end(), random);
                const auto middle = unknown.begin() + own_size;
                worlds.push_back({{unknown.begin(), middle}, {middle, unknown.end()}, 1.0});
            }
        };
        sample_worlds();
        const auto search = neural_options
            ? search_until(hypothetical, opponent, 3, worlds, deadline, workers, *neural_options)
            : search_to_round_end(hypothetical, opponent, worlds, deadline, workers);
        if (search.timed_out || (!search.reached_round_end && !neural_options)) {
            report.timed_out = search.timed_out;
            report.incomplete = !search.timed_out;
            return report;
        }
        const auto score_for = [](const std::vector<ScoredAction>& scores, Move action) {
            const auto scored = std::ranges::find_if(scores, [&](const ScoredAction& score) {
                const auto* move = std::get_if<Move>(&score.action);
                return move && *move == action;
            });
            if (scored == scores.end()) throw std::logic_error("missing hypothetical action score");
            return scored->score;
        };
        const auto& best = *std::ranges::max_element(search.scores, {}, &ScoredAction::score);
        double confirmed_gap = best.score - score_for(search.scores, canonical);
        if (confirmed_gap > gap_threshold && neural_options) {
            sample_worlds();
            const auto confirm = search_until(hypothetical, opponent, 5, worlds, deadline, workers, *neural_options);
            if (confirm.timed_out) {
                report.timed_out = true;
                return report;
            }
            const double confirmation_gap = score_for(confirm.scores, std::get<Move>(best.action))
                                          - score_for(confirm.scores, canonical);
            confirmed_gap = std::min(confirmed_gap, confirmation_gap);
        }
        if (confirmed_gap <= gap_threshold) {
            ++report.good;
        } else {
            ++report.bad;
            penalties.emplace_back(index, neural_options ? neural_hand_multiplier(confirmed_gap) : 0.2);
        }
    }

    if (std::chrono::steady_clock::now() >= deadline) {
        report.timed_out = true;
        return report;
    }
    if (penalties.empty() || penalties.size() == hands_.size()) return report;
    for (const auto& [index, multiplier] : penalties) {
        auto& candidate = hands_[index];
        const double previous = candidate.weight;
        candidate.weight *= multiplier;
        if (weight_log && weight_log->remaining > 0) {
            --weight_log->remaining;
            auto& output = weight_log->output;
            output << "Downweighted current hand:";
            for (auto tile : tiles_from(candidate.hand)) {
                output << " [" << tile.high() << ',' << tile.low() << ']';
            }
            output << " | weight " << previous << " -> " << candidate.weight
                   << " (x" << multiplier << ")\n";
        }
    }
    report.updated = true;
    return report;
}

SampledInferenceReport HandCandidates::reweight_samples(
    std::span<SearchSample> samples, std::span<const HandInferenceEvidence> evidence,
    std::mt19937 random, std::chrono::steady_clock::time_point deadline,
    const SettlementSearchOptions& options) const {
    SampledInferenceReport result;
    if (evidence.empty() || samples.size() < 2) return result;

    HandCandidates sampled(observer_, true);
    std::unordered_map<Mask, std::size_t> indices;
    std::vector<std::size_t> sample_indices;
    sample_indices.reserve(samples.size());
    for (const auto& sample : samples) {
        const Mask hand = mask(sample.opponent_hand);
        const auto [entry, inserted] = indices.try_emplace(hand, sampled.hands_.size());
        if (inserted) sampled.hands_.push_back({hand});
        sample_indices.push_back(entry->second);
    }
    if (sampled.hands_.size() < 2) return result;
    result.hands_checked = sampled.hands_.size();

    for (const auto& move : evidence) {
        const auto report = sampled.revisit_move(move.before, move.move, move.restored_tiles,
                                                  random, deadline, 1, options, sampled.hands_.size());
        if (report.timed_out) {
            result.timed_out = true;
            break;
        }
        ++result.moves_checked;
    }
    for (const auto& hand : sampled.hands_) result.downweighted += hand.weight < 1.0;
    for (std::size_t i = 0; i < samples.size(); ++i) {
        samples[i].weight *= sampled.hands_[sample_indices[i]].weight;
    }
    return result;
}

void log_inference(std::ostream& log, const InferenceReport& report) {
    if (report.candidates < 2) return;
    if (report.too_many_hands) {
        log << "Bayes skipped: " << report.candidates << " feasible hands. Kept hard evidence.\n" << std::flush;
        return;
    }
    log << "Bayes hand update: " << report.candidates
        << " candidates, " << report.good << " good, " << report.bad << " bad, "
        << report.forced << " forced. ";
    if (report.timed_out) log << "Deadline reached. Kept hard evidence.";
    else if (report.incomplete) log << "Search did not settle all sampled branches. Kept hard evidence.";
    else if (report.updated) log << "Updated weights.";
    else log << "Weights unchanged.";
    log << '\n' << std::flush;
}

DecisionSamples HandCandidates::sample_for_search(const Game& position, std::size_t breadth,
                                                   std::mt19937& random, bool use_weights) const {
    constexpr std::size_t exhaustive_hand_limit = 32;
    if (hands_.empty() || hands_.size() > exhaustive_hand_limit) {
        return {sample(position, breadth, random, use_weights)};
    }

    constexpr std::array<std::size_t, 4> permutations{1, 1, 2, 6};
    const auto boneyard_size = position.boneyard().size();
    const bool all_draw_orders = boneyard_size < permutations.size();
    const auto total_scenarios = all_draw_orders ? hands_.size() * permutations[boneyard_size]
                                                : std::max(breadth, hands_.size());
    DecisionSamples result{{}, true, all_draw_orders};
    result.worlds.reserve(total_scenarios);
    const Mask unknown = unknown_tiles(position, observer_);
    const auto draws_per_hand = total_scenarios / hands_.size();
    const auto extra_draws = total_scenarios % hands_.size();
    for (std::size_t index = 0; index < hands_.size(); ++index) {
        const auto& candidate = hands_[index];
        const auto hand = tiles_from(candidate.hand);
        auto draw_order = tiles_from(unknown & ~candidate.hand);
        const auto draw_count = draws_per_hand + (index < extra_draws);
        const double weight = (use_weights ? candidate.weight : 1.0) / draw_count;
        for (std::size_t i = 0; i < draw_count; ++i) {
            if (!all_draw_orders) std::shuffle(draw_order.begin(), draw_order.end(), random);
            result.worlds.push_back({hand, draw_order, weight});
            if (all_draw_orders) std::ranges::next_permutation(draw_order, {}, &Domino::id);
        }
    }
    return result;
}

DecisionSamples HandCandidates::sample_reweighted(
    const Game& position, std::size_t breadth, std::mt19937& random,
    const std::function<void(std::span<SearchSample>)>& reweight) const {
    if (hands_.empty()) return {};
    std::vector<SearchSample> hands;
    hands.reserve(hands_.size());
    for (const auto& candidate : hands_) {
        hands.push_back({tiles_from(candidate.hand), {}, 1.0});
    }
    reweight(hands);
    auto posterior = *this;
    posterior.bayesian_ = true;
    for (std::size_t i = 0; i < hands.size(); ++i) {
        posterior.hands_[i].weight = hands[i].weight;
    }
    return posterior.sample_for_search(position, breadth, random);
}

}  // namespace dominoes
