#include "dominoes/greedy.hpp"
#include "dominoes/computer_player.hpp"
#include "dominoes/hand_candidates.hpp"
#include "dominoes/neural_search.hpp"
#include "dominoes/win_probability.hpp"

#include <algorithm>
#include <atomic>
#include <iostream>
#include <syncstream>
#include <thread>

namespace {
using namespace dominoes;
using Clock = std::chrono::steady_clock;
constexpr auto budget = std::chrono::seconds(2);
constexpr std::array<std::array<int, 2>, 5> starting_scores{{
    {0, 0}, {75, 75}, {115, 60}, {140, 100}, {145, 145},
}};

struct Outcome {
    Seat winner;
    int first;
    int second;
    int rounds;
    int search_timeouts;
    int inference_timeouts;
    double seconds;
};

Outcome play_immediate(const std::array<int, 2>& scores, std::optional<Seat> opener, unsigned seed,
                       const NeuralSearch& model, const WinProbability& table) {
    Game game(scores[0], scores[1], opener, 250, MatchEnd::immediate);
    std::mt19937 deals(seed), first_random(seed ^ 0x319a4c41U), second_random(seed ^ 0x6d65b133U);
    ComputerPlayer first(game, first_random, seed ^ 0x319a4c41U, Strength::fast,
                         model, table, nullptr, 1, Seat::first);
    ComputerPlayer second(game, second_random, seed ^ 0x6d65b133U, Strength::fast, model, table);
    const auto start = Clock::now();
    int rounds = 0;
    int inference_timeouts = 0;
    while (!game.winner()) {
        if (game.phase() == Phase::awaiting_deal) {
            auto tiles = Domino::all();
            std::shuffle(tiles.begin(), tiles.end(), deals);
            if (!game.deal(tiles)) throw std::logic_error("Rejected paired deal");
            ++rounds;
            first.start_round();
            second.start_round();
        }
        Action action = PlayHighestDouble{};
        if (const auto seat = game.active_seat()) {
            auto& bot = *seat == Seat::first ? first : second;
            if (bot.needs_inference()) bot.infer();
            inference_timeouts += bot.timed_out();
            action = bot.choose();
        }
        std::optional<Game> previous_first, previous_second;
        if (first.needs_position_before(action)) previous_first = game;
        if (second.needs_position_before(action)) previous_second = game;
        const auto result = game.apply(action).value();
        if (!result.round && !game.winner()) {
            first.observe(result, std::move(previous_first));
            second.observe(result, std::move(previous_second));
        }
    }
    return {*game.winner(), game.player(Seat::first).score, game.player(Seat::second).score, rounds,
            -1, inference_timeouts, std::chrono::duration<double>(Clock::now() - start).count()};
}

Outcome play(const std::array<int, 2>& scores, std::optional<Seat> opener, unsigned seed,
             const std::array<const SettlementSearchOptions*, 2>& policies,
             const std::array<std::size_t, 2>& breadths, int target) {
    Game game(scores[0], scores[1], opener, target);
    std::mt19937 deals(seed);
    std::array<std::mt19937, 2> moves{std::mt19937(seed ^ 0x319a4c41U),
                                      std::mt19937(seed ^ 0x6d65b133U)};
    std::array<std::mt19937, 2> inference{std::mt19937(seed ^ 0x9e3779b9U),
                                          std::mt19937(seed ^ 0x7f4a7c15U)};
    std::array<std::optional<HandCandidates>, 2> beliefs;
    const auto start = Clock::now();
    int rounds = 0;
    int search_timeouts = 0;
    int inference_timeouts = 0;
    while (!game.winner()) {
        if (game.phase() == Phase::awaiting_deal) {
            auto tiles = Domino::all();
            std::shuffle(tiles.begin(), tiles.end(), deals);
            if (!game.deal(tiles)) throw std::logic_error("Rejected paired deal");
            for (const auto seat : {Seat::first, Seat::second}) {
                const auto other = seat == Seat::first ? Seat::second : Seat::first;
                beliefs[static_cast<int>(seat)].emplace(
                    seat, game.player(seat).hand, game.player(other).hand.size(), true);
            }
        }
        Action action = PlayHighestDouble{};
        const auto seat = game.active_seat();
        const auto legal = game.legal_actions();
        if (seat && legal.size() == 1) action = legal.front();
        if (seat && legal.size() > 1) {
            const auto index = static_cast<int>(*seat);
            const auto deadline = Clock::now() + budget;
            const auto worlds = beliefs[index]->sample_for_search(game, breadths[index], moves[index]).worlds;
            TimedSearchResult result;
            if (!worlds.empty()) {
                result = search_until(game, *seat, std::min(9, NeuralSearch::max_depth(game)),
                                      worlds, deadline, 1, *policies[index]);
            }
            search_timeouts += result.timed_out;
            const auto best = std::ranges::max_element(result.scores, {}, &ScoredAction::score);
            action = best != result.scores.end() ? best->action : choose_greedy_action(game, moves[index]).value();
        }
        const auto before = game;
        const auto result = game.apply(action).value();
        if (result.round) {
            ++rounds;
            continue;
        }
        for (const auto observer : {Seat::first, Seat::second}) {
            const auto i = static_cast<int>(observer);
            if (result.actor && result.actor != observer && std::holds_alternative<Move>(action)) {
                const auto report = beliefs[i]->observe_with_inference(
                    before, game, result, inference[i], Clock::now() + budget, 1, policies[i], 1000);
                inference_timeouts += report.timed_out;
            } else {
                beliefs[i]->observe(game, result);
            }
        }
    }
    return {*game.winner(), game.player(Seat::first).score, game.player(Seat::second).score,
            rounds, search_timeouts, inference_timeouts, std::chrono::duration<double>(Clock::now() - start).count()};
}
}  // namespace

int main(int argc, char** argv) {
    const auto mode = argc >= 8 ? std::string_view(argv[7]) : std::string_view{};
    const bool compare_fast = mode == "--compare-fast" && argc == 12;
    const bool compare = (mode == "--compare" && argc == 12) || compare_fast;
    const bool calibrate_openers = mode == "--calibrate-openers" && argc == 9;
    const bool calibrate_250_early = mode == "--calibrate-250-early" && argc == 9;
    const bool calibrate_250_zero = mode == "--calibrate-250-zero" && argc == 9;
    const bool immediate = mode == "--calibrate-250-immediate" && argc == 9;
    const bool immediate_topup = mode == "--calibrate-250-immediate-topup" && argc == 9;
    const bool immediate_new = mode == "--calibrate-250-immediate-new" && argc == 9;
    const bool calibrate_250 = (mode == "--calibrate-250" && argc == 9) ||
                               calibrate_250_early || calibrate_250_zero;
    const bool immediate_rules = immediate || immediate_topup || immediate_new;
    const bool calibrate = (mode == "--calibrate" && argc == 9) || calibrate_openers || calibrate_250 ||
                           immediate_rules;
    if (argc != 7 && !(argc == 8 && (mode == "--grid" || mode == "--checks")) && !compare && !calibrate) {
        std::cerr << "Usage: opening_advantage DEALS_PER_SCORE CONCURRENT_DEALS FIRST_SEED OPENING MIDGAME LATE "
                     "[--grid|--checks|--calibrate TABLE|--calibrate-250 TABLE|--calibrate-250-early TABLE|--calibrate-250-zero TABLE|--calibrate-250-immediate TABLE|--calibrate-250-immediate-topup TABLE|--calibrate-250-immediate-new TABLE|--calibrate-openers TABLE|--compare|--compare-fast WIN_OPENING WIN_MIDGAME WIN_LATE TABLE]\n";
        return 1;
    }
    const int pairs = std::stoi(argv[1]);
    const int workers = std::stoi(argv[2]);
    const auto first_seed = static_cast<unsigned>(std::stoul(argv[3]));
    if (pairs < 1 || workers < 1) return 1;
    const NeuralSearch model{ValueOrder(argv[4]), ValueOrder(argv[5]), ValueOrder(argv[6])};
    const auto phases = model.phases();
    auto options = model.options(phases);
    std::optional<NeuralSearch> win_model;
    std::optional<WinProbability> table;
    if (calibrate) {
        table.emplace(argv[8]);
        options.round_value = std::cref(*table);
    }
    std::array<OrderingPhase, 3> win_phases{};
    SettlementSearchOptions win_options;
    if (compare) {
        win_model.emplace(NeuralSearch{ValueOrder(argv[8]), ValueOrder(argv[9]), ValueOrder(argv[10])});
        table.emplace(argv[11]);
        win_phases = win_model->phases();
        win_options = win_model->options(win_phases);
        win_options.round_value = std::cref(*table);
    }
    std::vector<std::array<int, 2>> scores_to_test;
    if (compare_fast) {
        scores_to_test = {{0, 0}};
    } else if (compare) {
        scores_to_test = {{0, 0}, {115, 60}};
    } else if (immediate_topup) {
        scores_to_test = {{245, 245}, {245, 235}, {235, 235}};
    } else if (immediate_new) {
        scores_to_test = {{245, 240}, {240, 240}, {240, 235}};
    } else if (immediate) {
        constexpr std::array levels{245, 235, 220, 190, 150, 100, 0};
        for (int first : levels) {
            for (int second : levels) {
                if (second <= first) scores_to_test.push_back({first, second});
            }
        }
    } else if (mode == "--grid") {
        constexpr std::array levels{145, 125, 105, 75, 35, 0};
        for (int first : levels) {
            for (int second : levels) {
                if (second <= first) scores_to_test.push_back({first, second});
            }
        }
    } else if (calibrate_250_early) {
        scores_to_test = {{100, 50}};
    } else if (calibrate_250_zero) {
        scores_to_test = {{0, 0}};
    } else if (calibrate_250) {
        scores_to_test = {{0, 0}, {100, 50}, {175, 125}, {215, 160}, {235, 220}};
    } else if (calibrate_openers) {
        scores_to_test = {{135, 120}};
    } else if (calibrate) {
        scores_to_test = {{0, 0}, {115, 60}, {135, 120}};
    } else if (mode == "--checks") {
        scores_to_test = {{115, 60}, {135, 120}};
    } else {
        scores_to_test.assign(starting_scores.begin(), starting_scores.end());
    }
    const unsigned scenarios = mode.empty() || compare || calibrate_openers || calibrate_250_zero ? 2 : 3;
    const int jobs = pairs * static_cast<int>(scores_to_test.size());
    std::cout << "first_start,second_start,seed,opener,winner,first_final,second_final,rounds,"
                 "search_timeouts,inference_timeouts,seconds";
    if (compare) std::cout << ",win_probability_seat";
    std::cout << '\n' << std::flush;
    std::atomic<int> next{0};
    std::vector<std::jthread> pool;
    for (int worker = 0; worker < workers; ++worker) {
        pool.emplace_back([&] {
            for (int job = next.fetch_add(1); job < jobs; job = next.fetch_add(1)) {
                const auto& scores = scores_to_test[job % scores_to_test.size()];
                const unsigned seed = first_seed + static_cast<unsigned>(job);
                std::ostringstream rows;
                std::array<unsigned, 3> order{0, 1, 2};
                std::mt19937 order_random(seed ^ 0x2cc41afaU);
                std::shuffle(order.begin(), order.begin() + scenarios, order_random);
                for (const auto index : std::span(order).first(scenarios)) {
                    const auto opening_index = compare
                        ? (scores[0] == 0 ? 2U : static_cast<unsigned>(job / scores_to_test.size()) % 2)
                        : index;
                    const auto opener = opening_index < 2 ? std::optional{static_cast<Seat>(opening_index)} : std::nullopt;
                    std::array<const SettlementSearchOptions*, 2> policies{&options, &options};
                    if (compare) policies[index] = &win_options;
                    std::array<std::size_t, 2> breadths{16, 16};
                    if (calibrate) breadths.fill(64);
                    if (compare_fast) breadths[index] = 64;
                    const auto result = immediate_rules ? play_immediate(scores, opener, seed, model, *table)
                        : play(scores, opener, seed, policies, breadths, calibrate_250 ? 250 : 150);
                    rows << scores[0] << ',' << scores[1] << ',' << seed << ',' << opening_index << ','
                         << static_cast<int>(result.winner) << ',' << result.first << ',' << result.second
                         << ',' << result.rounds << ',' << result.search_timeouts << ','
                         << result.inference_timeouts << ',' << result.seconds;
                    if (compare) rows << ',' << index;
                    rows << '\n';
                }
                std::osyncstream(std::cout) << rows.str() << std::flush;
            }
        });
    }
}
