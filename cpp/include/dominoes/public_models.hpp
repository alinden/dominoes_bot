#pragma once

#include "dominoes/search.hpp"

#include <algorithm>
#include <cmath>
#include <filesystem>
#include <fstream>
#include <stdexcept>
#include <string_view>

namespace dominoes::public_models {

constexpr std::size_t jellyfish_last_scored_board_size = 7;
constexpr std::size_t context_size = 108;
constexpr std::size_t event_size = 148;
constexpr std::size_t max_hidden_size = 64;
constexpr std::size_t scorer_size = 64;
using Context = std::array<float, context_size>;
using Event = std::array<float, event_size>;
using Hidden = std::array<float, max_hidden_size>;
using Scorer = std::array<float, scorer_size>;

inline Seat other(Seat seat) { return seat == Seat::first ? Seat::second : Seat::first; }

inline void require(bool condition, const char* message) {
    if (!condition) throw std::runtime_error(message);
}

// Keep these offsets matched to snapshot() and action_feature() in train_hand_inference.py.
inline Context features(const Game& game, Seat observer) {
    Context context{};
    const auto& own = game.player(observer);
    const auto& opponent = game.player(other(observer));
    const auto& board = game.board();
    for (auto tile : own.hand) context[tile.id()] = 1;
    for (auto tile : Domino::all()) if (board.contains(tile)) context[28 + tile.id()] = 1;
    for (std::size_t i = 0; i < 4; ++i) {
        const auto& chain = board.chain(static_cast<Direction>(i));
        context[56 + 8 * i + (chain.empty() ? 7 : chain.front().exposed_pip())] = 1;
        context[96 + i] = chain.size() / 28.0f;
    }
    context[88 + (board.spinner() ? board.spinner()->tile().high() : 7)] = 1;
    context[100] = own.score / 250.0f;
    context[101] = opponent.score / 250.0f;
    context[102] = own.hand.size() / 14.0f;
    context[103] = opponent.hand.size() / 14.0f;
    context[104] = game.boneyard().size() / 14.0f;
    context[105] = board.score() / 30.0f;
    context[106] = static_cast<int>(board.shape()) / 4.0f;
    context[107] = game.active_seat() == observer;
    return context;
}

inline Event event_features(const Context& before, const TurnResult& event, Seat observer,
                     std::optional<Domino> drawn) {
    Event result{};
    std::ranges::copy(before, result.begin());
    const int type = std::holds_alternative<Move>(event.action) ? 0
                   : std::holds_alternative<PlayHighestDouble>(event.action) ? 1
                   : std::holds_alternative<Draw>(event.action) ? 2 : 3;
    result[108 + type] = 1;
    const bool own = event.actor == observer;
    const auto tile = event.placement ? event.placement->tile.id() : own && drawn ? drawn->id() : 28;
    result[112 + tile] = 1;
    result[141 + (event.placement ? static_cast<int>(event.placement->direction) : 4)] = 1;
    result[146] = own;
    result[147] = event.play_points / 30.0f;
    return result;
}

inline std::vector<float> tensor(std::istream& input, std::string_view name, std::size_t size) {
    std::string actual_name;
    std::size_t actual_size;
    require(static_cast<bool>(input >> actual_name >> actual_size) &&
            actual_name == name && actual_size == size, "invalid tensor name or shape");
    std::vector<float> values(size);
    for (float& value : values) {
        require(static_cast<bool>(input >> value) && std::isfinite(value), "invalid tensor value");
    }
    return values;
}

inline float linear(const std::vector<float>& weights, std::size_t row, std::span<const float> input,
             float bias = 0) {
    const auto* start = weights.data() + row * input.size();
    for (float value : input) bias += *start++ * value;
    return bias;
}

inline float sigmoid(float x) {
    return 1.0f / (1.0f + std::exp(-x));
}

class HandRanker {
public:
    explicit HandRanker(const std::filesystem::path& path) {
        std::ifstream input(path);
        load(input);
    }

    explicit HandRanker(std::istream& input) { load(input); }

private:
    void load(std::istream& input) {
        std::string version;
        require(static_cast<bool>(input >> version), "missing ranker file");
        require(version == "hand-ranker-gru32-v1" || version == "hand-ranker-gru64-v1", "invalid ranker file");
        hidden_size = version == "hand-ranker-gru64-v1" ? 64 : 32;
        input_weights = tensor(input, "gru.weight_ih_l0", 3 * hidden_size * event_size);
        hidden_weights = tensor(input, "gru.weight_hh_l0", 3 * hidden_size * hidden_size);
        input_bias = tensor(input, "gru.bias_ih_l0", 3 * hidden_size);
        hidden_bias = tensor(input, "gru.bias_hh_l0", 3 * hidden_size);
        context_weights = tensor(input, "context.0.weight", scorer_size * (context_size + hidden_size));
        context_bias = tensor(input, "context.0.bias", scorer_size);
        hand_weights = tensor(input, "hand.weight", scorer_size * 28);
        scorer_weights = tensor(input, "scorer.1.weight", scorer_size * scorer_size);
        scorer_bias = tensor(input, "scorer.1.bias", scorer_size);
        output_weights = tensor(input, "scorer.3.weight", scorer_size);
        output_bias = tensor(input, "scorer.3.bias", 1).front();
        require(!(input >> version), "unexpected trailing ranker data");
    }

public:
    Scorer encode(const Context& context, std::span<const Event> history) const {
        Hidden hidden{};
        for (const auto& event : history) {
            Hidden next{};
            for (std::size_t i = 0; i < hidden_size; ++i) {
                const auto in = [&](std::size_t row) { return linear(input_weights, row, event, input_bias[row]); };
                const auto mem = [&](std::size_t row) { return linear(hidden_weights, row, std::span(hidden).first(hidden_size), hidden_bias[row]); };
                const auto reset = sigmoid(in(i) + mem(i));
                const auto update = sigmoid(in(i + hidden_size) + mem(i + hidden_size));
                const auto candidate = std::tanh(in(i + 2 * hidden_size) + reset * mem(i + 2 * hidden_size));
                next[i] = candidate + update * (hidden[i] - candidate);
            }
            hidden = next;
        }
        std::array<float, context_size + max_hidden_size> combined{};
        std::ranges::copy(context, combined.begin());
        std::ranges::copy(std::span(hidden).first(hidden_size), combined.begin() + context_size);
        Scorer encoded{};
        for (std::size_t i = 0; i < scorer_size; ++i) {
            encoded[i] = std::max(0.0f, linear(context_weights, i, std::span(combined).first(context_size + hidden_size), context_bias[i]));
        }
        return encoded;
    }

    float score(const Scorer& encoded, TileMask hand) const {
        Scorer input{}, output{};
        for (std::size_t i = 0; i < scorer_size; ++i) {
            float value = 0;
            for (std::size_t tile = 0; tile < 28; ++tile) {
                if (hand & (TileMask{1} << tile)) value += hand_weights[i * 28 + tile];
            }
            input[i] = std::max(0.0f, encoded[i] + value);
        }
        for (std::size_t i = 0; i < scorer_size; ++i) {
            output[i] = std::max(0.0f, linear(scorer_weights, i, input, scorer_bias[i]));
        }
        return linear(output_weights, 0, output, output_bias);
    }

    void reweight(const Context& context, std::span<const Event> history,
                  std::span<SearchSample> samples) const {
        const auto encoded = encode(context, history);
        std::vector<float> scores;
        scores.reserve(samples.size());
        for (const auto& sample : samples) {
            TileMask hand = 0;
            for (auto tile : sample.opponent_hand) hand |= tile_bit(tile);
            scores.push_back(score(encoded, hand));
        }
        const auto max = *std::ranges::max_element(scores);
        for (std::size_t i = 0; i < samples.size(); ++i) {
            samples[i].weight *= std::exp(static_cast<double>(scores[i] - max));
        }
    }

private:
    std::size_t hidden_size;
    std::vector<float> input_weights, hidden_weights, input_bias, hidden_bias;
    std::vector<float> context_weights, context_bias, hand_weights;
    std::vector<float> scorer_weights, scorer_bias, output_weights;
    float output_bias;
};

class PublicMoveScorer {
public:
    explicit PublicMoveScorer(const std::filesystem::path& path) {
        std::ifstream input(path);
        load(input);
    }

    explicit PublicMoveScorer(std::istream& input) { load(input); }

private:
    void load(std::istream& input) {
        std::string version;
        require(static_cast<bool>(input >> version), "missing public scorer");
        has_gru = version == "public-move-mlp3x256-gru-v1";
        layers = has_gru || version == "public-move-mlp3x256-v1" || version == "public-move-mlp3x128-v1" ? 3 :
            version == "public-move-mlp2x64-v1" ? 2 : 1;
        require(layers > 1 || version == "public-move-mlp32-v1", "invalid public scorer");
        width = layers == 3 ? (version == "public-move-mlp3x128-v1" ? 128 : 256) : layers == 2 ? 64 : 32;
        hidden_weights = tensor(input, "0.weight", width * (inputs + (has_gru ? scorer_size : 0)));
        hidden_bias = tensor(input, "0.bias", width);
        for (std::size_t layer = 1; layer < layers; ++layer) {
            const auto name = std::to_string(2 * layer);
            extra_weights.push_back(tensor(input, name + ".weight", width * width));
            extra_bias.push_back(tensor(input, name + ".bias", width));
        }
        const auto output_name = std::to_string(2 * layers);
        output_weights = tensor(input, output_name + ".weight", width);
        output_bias = tensor(input, output_name + ".bias", 1).front();
        require(!(input >> version), "unexpected trailing public scorer data");
    }

public:
    std::vector<ScoredAction> scores(const Game& game, Seat seat, std::span<const Event> history,
                                     std::span<const Action> actions, const HandRanker* ranker = nullptr) const {
        std::array<float, inputs + scorer_size> input{};
        auto scorer_input = std::span(input).first(inputs + (has_gru ? scorer_size : 0));
        const auto context = features(game, seat);
        std::ranges::copy(context, input.begin());
        for (std::size_t i = 0; i < std::min<std::size_t>(8, history.size()); ++i) {
            std::ranges::copy(std::span(history[history.size() - i - 1]).subspan(context_size),
                              input.begin() + context_size + 40 * i);
        }
        if (has_gru) {
            require(ranker != nullptr, "GRU public scorer requires a hand ranker");
            const auto encoded = ranker->encode(context, history);
            std::ranges::copy(encoded, input.begin() + inputs);
        }
        std::vector<ScoredAction> result;
        for (const auto& action : actions) {
            const auto& move = std::get<Move>(action);
            const auto tile_index = context_size + 320 + move.tile.id();
            const auto direction_index = context_size + 348 + static_cast<int>(move.direction);
            input[tile_index] = input[direction_index] = 1;
            const int points = game.board().place(move.tile, move.direction)->score();
            input[inputs - 1] = points % 5 == 0 ? points / 30.0f : 0;
            std::array<float, 256> hidden{};
            for (std::size_t i = 0; i < width; ++i) {
                hidden[i] = std::max(0.0f, linear(hidden_weights, i, scorer_input, hidden_bias[i]));
            }
            for (std::size_t layer = 0; layer < extra_weights.size(); ++layer) {
                std::array<float, 256> next{};
                for (std::size_t i = 0; i < width; ++i) {
                    next[i] = std::max(0.0f, linear(extra_weights[layer], i, std::span(hidden).first(width),
                                                    extra_bias[layer][i]));
                }
                hidden = next;
            }
            result.push_back({action, sigmoid(linear(output_weights, 0, std::span(hidden).first(width), output_bias))});
            input[tile_index] = input[direction_index] = 0;
        }
        return result;
    }

private:
    static constexpr std::size_t inputs = context_size + 320 + 32 + 1;
    std::vector<float> hidden_weights, hidden_bias, output_weights;
    std::vector<std::vector<float>> extra_weights, extra_bias;
    std::size_t width;
    std::size_t layers;
    bool has_gru;
    float output_bias;
};

}  // namespace dominoes::public_models
