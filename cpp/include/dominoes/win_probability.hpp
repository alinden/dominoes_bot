#pragma once

#include "dominoes/game.hpp"

#include <cmath>
#include <fstream>
#include <stdexcept>

namespace dominoes {

class WinProbability {
public:
    explicit WinProbability(const char* path) {
        std::ifstream in(path);
        read(in);
    }

    explicit WinProbability(std::istream& in) { read(in); }

private:
    void read(std::istream& in) {
        for (auto& plane : table_) {
            for (auto& row : plane) {
                for (auto& value : row) {
                    if (!(in >> value) || !std::isfinite(value) || value < 0.0 || value > 1.0) {
                        throw std::runtime_error("Invalid win-probability table");
                    }
                    value = 2 * value - 1;
                }
            }
        }
        if (in >> std::ws && !in.eof()) throw std::runtime_error("Unexpected data after win-probability table");
    }

public:
    double operator()(const Game& game, Seat perspective, const RoundResult& round) const {
        if (const auto winner = game.winner()) return *winner == perspective ? 1.0 : -1.0;
        const auto opponent = perspective == Seat::first ? Seat::second : Seat::first;
        const auto& own = game.player(perspective);
        const auto& other = game.player(opponent);
        const auto opening = round.reason == RoundEnd::locked ? 2 : own.hand.empty() ? 0 : 1;
        // All scores at a round boundary are multiples of five. Any higher tie
        // has the same winning condition as 145–145.
        const auto cell = [](int score) { return score >= 145 ? 29 : score / 5; };
        return table_[opening][cell(own.score)][cell(other.score)];
    }

private:
    std::array<std::array<std::array<double, 30>, 30>, 3> table_{};
};

}  // namespace dominoes
