#pragma once

#include "dominoes/game.hpp"
#include "dominoes/score_projection.hpp"

#include <cmath>
#include <fstream>
#include <stdexcept>

namespace dominoes {

class WinProbability {
public:
    explicit WinProbability(const char* path, MatchEnd match_end = MatchEnd::finish_round) {
        std::ifstream in(path);
        read(in, match_end);
    }

    explicit WinProbability(std::istream& in, MatchEnd match_end = MatchEnd::finish_round) {
        read(in, match_end);
    }

private:
    static double read_value(std::istream& in) {
        double value;
        if (!(in >> value) || !std::isfinite(value) || value < 0.0 || value > 1.0) {
            throw std::runtime_error("Invalid win-probability table");
        }
        return 2 * value - 1;
    }

    static void check_end(std::istream& in) {
        if (in >> std::ws && !in.eof()) throw std::runtime_error("Unexpected data after win-probability table");
    }

    void read(std::istream& in, MatchEnd match_end) {
        if (match_end == MatchEnd::immediate) {
            immediate_table_.resize(3 * 50 * 50);
            for (auto& value : immediate_table_) value = read_value(in);
            check_end(in);
            return;
        }
        for (auto& plane : table_) {
            for (auto& row : plane) {
                for (auto& value : row) {
                    value = read_value(in);
                }
            }
        }
        check_end(in);
        // 200 paired self-play deals at 100–50 in the 250-point variant.
        constexpr std::array observed{157 / 200.0, 128 / 200.0, 143 / 200.0};
        for (std::size_t opening = 0; opening < observed.size(); ++opening) {
            anchor_correction_[opening] = 2 * observed[opening] - 1 - projected_estimate(100, 50, opening);
        }
    }

public:
    double operator()(const Game& game, Seat perspective, const RoundResult& round) const {
        if (const auto winner = game.winner()) return *winner == perspective ? 1.0 : -1.0;
        const auto opponent = perspective == Seat::first ? Seat::second : Seat::first;
        const auto& own = game.player(perspective);
        const auto& other = game.player(opponent);
        const auto opening = round.reason == RoundEnd::locked ? 2 : own.hand.empty() ? 0 : 1;
        return estimate(own.score, other.score, game.target_score(), opening);
    }

    double estimate(int own, int other, int target, std::size_t opening) const {
        if (!immediate_table_.empty()) {
            const int offset = 250 - target;
            return immediate_table_.at((opening * 50 + (own + offset) / 5) * 50 + (other + offset) / 5);
        }
        const auto& plane = table_.at(opening);
        // Above-target ties have the same winning condition as target minus five.
        if (target == 150) return plane[std::min(own / 5, 29)][std::min(other / 5, 29)];

        const double base = projected_estimate(own, other, opening, target);
        if (target != 250) return base;
        const int trailing = std::min(own, other);
        const int lead = std::abs(own - other);
        // Keep the correction local and leave the direct 150-point mapping intact.
        const auto taper = [](int value) { return std::max(0.0, 1.0 - std::abs(value - 50) / 50.0); };
        const double weight = taper(trailing) * taper(lead);
        const auto leader_opener = own >= other || opening == 2 ? opening : 1 - opening;
        const double correction = anchor_correction_[leader_opener] * (own >= other ? weight : -weight);
        return std::clamp(base + correction, -1.0, 1.0);
    }

private:
    double projected_estimate(int own, int other, std::size_t opening, int target = 250) const {
        const auto& plane = table_[opening];
        const auto [own_projected, other_projected] = project_scores_to_150(own, other, target);
        const double x = std::clamp(own_projected / 5.0, 0.0, 29.0);
        const double y = std::clamp(other_projected / 5.0, 0.0, 29.0);
        const auto i = static_cast<std::size_t>(x);
        const auto j = static_cast<std::size_t>(y);
        const auto next_i = std::min<std::size_t>(i + 1, 29);
        const auto next_j = std::min<std::size_t>(j + 1, 29);
        return std::lerp(std::lerp(plane[i][j], plane[i][next_j], y - j),
                         std::lerp(plane[next_i][j], plane[next_i][next_j], y - j), x - i);
    }

    std::array<std::array<std::array<double, 30>, 30>, 3> table_{};
    std::array<double, 3> anchor_correction_{};
    std::vector<double> immediate_table_;
};

}  // namespace dominoes
