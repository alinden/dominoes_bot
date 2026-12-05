#include "dominoes/computer_player.hpp"
#include "dominoes/decision_log.hpp"
#include "dominoes/greedy.hpp"
#include "dominoes/hand_candidates.hpp"

#include <algorithm>
#include <charconv>
#include <cctype>
#include <chrono>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <sstream>
#include <stdexcept>
#include <string>
#include <string_view>
#include <thread>

namespace {

using namespace dominoes;
using namespace std::chrono_literals;

constexpr std::array<std::string_view, 4> direction_names{"left", "right", "up", "down"};

std::string_view name(Seat seat) {
    return seat == Seat::first ? "human" : "robot";
}

void print_tile(int first, int second) {
    std::cout << '[' << first << ',' << second << ']';
}

void print_tile(Domino tile) {
    print_tile(tile.high(), tile.low());
}

void print_board(const Game& game, bool show_bot_hand) {
    std::cout << "\n----------------------------------\n";
    for (auto seat : {Seat::first, Seat::second}) {
        const auto& player = game.player(seat);
        std::cout << name(seat) << (game.active_seat() == seat ? "*" : "")
                  << '(' << player.score << "):";
        for (auto tile : player.hand) {
            std::cout << ' ';
            if (seat == Seat::first || show_bot_hand) {
                print_tile(tile);
            } else {
                std::cout << "[x,x]";
            }
        }
        std::cout << '\n';
    }
    std::cout << "boneyard:";
    for (std::size_t i = 0; i < game.boneyard().size(); ++i) {
        std::cout << " [x,x]";
    }
    const auto& board = game.board();
    std::cout << "\ntiles: " << board.size() + game.boneyard().size() +
        game.player(Seat::first).hand.size() + game.player(Seat::second).hand.size();
    std::cout << "\nspinner: ";
    if (board.spinner()) {
        print_tile(board.spinner()->tile());
    } else {
        std::cout << "None";
    }
    for (std::size_t i = 0; i < direction_names.size(); ++i) {
        std::cout << '\n' << direction_names[i] << ':';
        std::string_view separator = " ";
        for (const auto& placed : board.chain(static_cast<Direction>(i))) {
            std::cout << separator;
            print_tile(placed.exposed_pip(), placed.reversed().exposed_pip());
            separator = " - ";
        }
    }
    std::cout << "\nboard score: " << board.score() << '\n';
}

void print_moves_help(const std::vector<Domino>& hand) {
    std::cout << "Your turn\nTiles:\n";
    for (std::size_t i = 0; i < hand.size(); ++i) {
        std::cout << i << ": ";
        print_tile(hand[i]);
        std::cout << '\n';
    }
    std::cout << "To move your 3rd tile left, type 'm 2 l'\n"
                 "Directions: l (left), r (right), u (up), d (down)\n"
                 "To draw, type 'd'\nTo pass, type 'p'\n";
}

std::optional<Action> parse_move(std::istringstream& input, const std::vector<Domino>& hand) {
    std::string index_text;
    std::string direction_text;
    if (!(input >> index_text >> direction_text)) {
        return std::nullopt;
    }
    std::size_t index = 0;
    const auto* end = index_text.data() + index_text.size();
    const auto [parsed, error] = std::from_chars(index_text.data(), end, index);
    const auto direction = std::string_view("lrud").find(static_cast<char>(
        std::tolower(static_cast<unsigned char>(direction_text.front()))));
    if (error != std::errc{} || parsed != end || index >= hand.size() ||
        direction == std::string_view::npos) {
        return std::nullopt;
    }
    return Move{hand[index], static_cast<Direction>(direction)};
}

std::optional<TurnResult> play_human(Game& game) {
    const auto& hand = game.player(Seat::first).hand;
    std::string line;
    while (std::cout << "Your move (h for help): " && std::getline(std::cin, line)) {
        std::istringstream input(line);
        std::string command;
        input >> command;
        if (command == "h") {
            print_moves_help(hand);
            continue;
        }
        std::optional<Action> action;
        if (command == "m") {
            action = parse_move(input, hand);
        } else if (command == "d") {
            action = Draw{};
        } else if (command == "p") {
            action = Pass{};
        }
        if (action) {
            if (auto result = game.apply(*action)) {
                return result;
            }
            std::cout << "Illegal action.\n";
        } else {
            std::cout << "Invalid command. Type 'h' for help.\n";
        }
    }
    std::cout << '\n';
    return std::nullopt;
}

void announce(const TurnResult& result) {
    if (!result.actor) {
        std::cout << "Nobody had a double. Redealing.\n";
        return;
    }
    std::cout << name(*result.actor) << ": ";
    if (result.placement) {
        std::cout << "Play ";
        print_tile(result.placement->tile);
        if (std::holds_alternative<PlayHighestDouble>(result.action)) {
            std::cout << " to start the round";
        } else {
            std::cout << ' ' << direction_names.at(static_cast<std::size_t>(result.placement->direction));
        }
    } else {
        std::cout << (std::holds_alternative<Draw>(result.action) ? "Draw" : "Pass");
    }
    std::cout << '\n';
    if (result.round) {
        std::cout << (result.round->reason == RoundEnd::locked ? "Locked round.\n" : "Dominoes!\n");
    }
    for (auto seat : {Seat::first, Seat::second}) {
        int points = result.actor == seat ? result.play_points : 0;
        if (result.round && result.round->bonus_recipient == seat) {
            points += result.round->bonus;
        }
        if (points > 0) {
            std::cout << name(seat) << ": score " << points << " points\n";
        }
    }
}

void show_robot_thinking() {
    std::cout << std::flush;
    for (auto dots : {".", "..", "..."}) {
        std::this_thread::sleep_for(500ms);
        std::cout << dots << std::endl;
    }
}

Action choose_bot_action(const Game& game, const std::optional<HandCandidates>& candidates,
                         int depth, std::size_t workers, std::mt19937& random, std::ostream* log) {
    if (candidates) {
        const auto legal = game.legal_actions();
        if (legal.size() == 1) {
            if (log) *log << "Forced action.\n";
            return legal.front();
        }

        const auto samples = candidates->sample_for_search(game, HandCandidates::search_samples, random);
        if (!samples.worlds.empty()) {
            auto scores = score_sampled_actions(game, Seat::second, depth, samples.worlds, workers);
            const auto chosen = std::ranges::max_element(scores, {}, &ScoredAction::score)->action;
            if (log) {
                log_search_scores(*log, depth, samples, scores);
            }
            return chosen;
        }
        if (log) *log << "No sampled hands available. Using greedy play.\n";
    } else if (log) {
        *log << "Greedy play.\n";
    }
    return choose_greedy_action(game, random).value();
}

constexpr std::array model_files{"opening.weights", "specialist.weights", "late.weights", "win-probability.txt"};

std::filesystem::path executable_path(const char* argv0) {
    std::filesystem::path path(argv0);
    std::error_code error;
    if (path.has_parent_path()) return std::filesystem::weakly_canonical(path, error);
    if (const char* environment_path = std::getenv("PATH")) {
#ifdef _WIN32
        constexpr char separator = ';';
#else
        constexpr char separator = ':';
#endif
        std::istringstream paths(environment_path);
        for (std::string directory; std::getline(paths, directory, separator);) {
            auto candidate = std::filesystem::path(directory) / path;
            if (std::filesystem::is_regular_file(candidate, error)) {
                return std::filesystem::weakly_canonical(candidate, error);
            }
        }
    }
    return path;
}

std::filesystem::path find_models(const char* argv0) {
    const auto installed = executable_path(argv0).parent_path() / DOMINOES_INSTALLED_MODEL_DIR;
    const auto has_models = [](const auto& directory) {
        return std::ranges::all_of(model_files, [&](const char* name) {
            return std::filesystem::is_regular_file(directory / name);
        });
    };
    if (has_models(installed)) return installed;
    if (has_models(std::filesystem::path(DOMINOES_MODEL_DIR))) return DOMINOES_MODEL_DIR;
    throw std::runtime_error("Model assets missing. Use --model-dir DIR or see the terminal setup in README.md.");
}

int play_match(bool show_bot_hand, bool use_search, int depth, std::size_t workers,
               int inference_seconds, std::ostream* decision_log,
               std::optional<Strength> strength, const std::filesystem::path& model_dir, int target) {
    Game game(0, 0, std::nullopt, target);
    const unsigned seed = std::random_device{}();
    std::mt19937 random(seed);
    std::mt19937 inference_random(std::random_device{}());
    std::optional<HandCandidates> candidates;
    std::optional<NeuralSearch> models;
    std::optional<WinProbability> table;
    std::optional<ComputerPlayer> neural;
    if (strength) {
        for (const auto* name : model_files) {
            if (!std::filesystem::is_regular_file(model_dir / name)) {
                throw std::runtime_error("Missing model asset: " + (model_dir / name).string());
            }
        }
        models.emplace(NeuralSearch{ValueOrder((model_dir / model_files[0]).string().c_str()),
                                    ValueOrder((model_dir / model_files[1]).string().c_str()),
                                    ValueOrder((model_dir / model_files[2]).string().c_str())});
        table.emplace((model_dir / model_files[3]).string().c_str());
        neural.emplace(game, random, seed, *strength, *models, *table, decision_log, workers);
    }
    const auto finish_turn = [&](const TurnResult& result) {
        announce(result);
        if (neural) {
            neural->observe(result);
        } else if (candidates) {
            candidates->observe(game, result);
        }
    };
    std::cout << "New Game! Target: " << target << " points. Finish the round.\n";
    while (!game.winner()) {
        switch (game.phase()) {
        case Phase::awaiting_deal: {
            auto tiles = Domino::all();
            std::shuffle(tiles.begin(), tiles.end(), random);
            if (!game.deal(tiles)) {
                throw std::logic_error("engine rejected a complete deal");
            }
            if (neural) neural->start_round();
            else if (use_search) {
                candidates.emplace(Seat::second, game.player(Seat::second).hand,
                                   game.player(Seat::first).hand.size(), inference_seconds > 0);
            }
            break;
        }
        case Phase::awaiting_highest_double:
            print_board(game, show_bot_hand);
            std::cout << "\nFirst Turn, playing the highest double." << std::endl;
            std::this_thread::sleep_for(2s);
            finish_turn(game.apply(PlayHighestDouble{}).value());
            break;
        case Phase::playing:
            print_board(game, show_bot_hand);
            if (game.active_seat() == Seat::first) {
                std::optional<Game> before;
                if (neural || inference_seconds > 0) before = game;
                const auto result = play_human(game);
                if (!result) {
                    return 0;
                }
                if (neural) {
                    announce(*result);
                    if (!std::holds_alternative<Move>(result->action)) before.reset();
                    neural->observe(*result, std::move(before));
                } else if (before && candidates) {
                    announce(*result);
                    const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(inference_seconds);
                    const auto evidence = candidates->observe_with_inference(
                        *before, game, *result, inference_random, deadline, workers);
                    if (decision_log) log_inference(*decision_log, evidence);
                } else {
                    finish_turn(*result);
                }
            } else {
                if (neural) {
                    if (neural->needs_inference()) {
                        std::cout << "Thinking about what you might have…" << std::endl;
                        neural->infer();
                    }
                    std::cout << "Thinking..." << std::endl;
                } else show_robot_thinking();
                if (decision_log && !neural) {
                    *decision_log << "ROBOT TURN (human " << game.player(Seat::first).score
                                  << ", robot " << game.player(Seat::second).score << ")\n";
                    if (candidates) candidates->log_estimates(*decision_log, game.player(Seat::first).hand);
                }
                const auto action = neural ? neural->choose()
                    : choose_bot_action(game, candidates, depth, workers, random, decision_log);
                if (decision_log) {
                    *decision_log << "FINAL DECISION: ";
                    log_action(*decision_log, action);
                    *decision_log << "\n\n" << std::flush;
                }
                finish_turn(game.apply(action).value());
            }
            break;
        case Phase::match_complete:
            break;
        }
    }
    print_board(game, show_bot_hand);
    std::cout << name(*game.winner()) << " wins the match.\n";
    return 0;
}

}  // namespace

int main(int argc, char* argv[]) {
    bool show_bot_hand = false;
    bool use_search = false;
    int depth = 3;
    int workers = 1;
    int inference_seconds = 0;
    const char* decision_log_path = nullptr;
    const char* model_dir = nullptr;
    std::optional<Strength> strength;
    bool legacy_options = false;
    int target = 150;
    for (int i = 1; i < argc; ++i) {
        const std::string_view argument = argv[i];
        if (argument == "--show-bot-hand") {
            show_bot_hand = true;
        } else if (argument == "--fast" || argument == "--full-strength") {
            if (strength) {
                std::cerr << "Choose one strength preset.\n";
                return 1;
            }
            strength = argument == "--fast" ? Strength::fast : Strength::full;
        } else if (argument == "--target") {
            const std::string_view value = i + 1 < argc ? argv[++i] : "";
            if (value != "150" && value != "250") {
                std::cerr << "--target requires 150, 200, or 250.\n";
                return 1;
            }
            target = value == "250" ? 250 : 150;
        } else if (argument == "--model-dir") {
            if (i + 1 == argc || std::string_view(argv[i + 1]).starts_with("--")) {
                std::cerr << "--model-dir requires a directory path.\n";
                return 1;
            }
            model_dir = argv[++i];
        } else if (argument == "--search") {
            legacy_options = use_search = true;
        } else if (argument == "--bayes") {
            if (inference_seconds == 0) inference_seconds = 15;
            legacy_options = use_search = true;
        } else if (argument == "--depth" || argument == "--workers" ||
                   argument == "--inference-time-seconds") {
            const std::string_view value = i + 1 < argc ? argv[++i] : "";
            const auto* end = value.data() + value.size();
            int& setting = argument == "--depth" ? depth
                : argument == "--workers" ? workers : inference_seconds;
            const auto [parsed, error] = std::from_chars(value.data(), end, setting);
            if (error != std::errc{} || parsed != end || setting < 1) {
                std::cerr << argument << " requires a positive integer.\n";
                return 1;
            }
            use_search = true;
            if (argument != "--workers") legacy_options = true;
        } else if (argument == "--log-decisions") {
            if (i + 1 == argc || std::string_view(argv[i + 1]).starts_with("--")) {
                std::cerr << "--log-decisions requires a file path.\n";
                return 1;
            }
            decision_log_path = argv[++i];
        } else if (argument == "--help" || argument == "-h") {
            std::cout << "Usage: bonefish-dominoes [--fast | --full-strength] [--model-dir DIR] [--target 150|200|250]\n"
                         "                [--search] [--depth N] [--workers N] [--bayes]\n"
                         "                [--inference-time-seconds N] [--show-bot-hand] [--log-decisions FILE]\n"
                         "Strength presets use the same neural engine as the browser.\n"
                         "--depth N enables search and sets its depth (default: 3).\n"
                         "--workers N enables search and sets its worker limit (default: 1).\n"
                         "--bayes enables inference with a 15-second budget per observed play.\n";
            return 0;
        } else {
            std::cerr << "Unknown option: " << argument << '\n';
            return 1;
        }
    }
    if (model_dir && !strength) strength = Strength::fast;
    if (strength && legacy_options) {
        std::cerr << "The strength presets set depth and inference. Use --workers to tune native search.\n";
        return 1;
    }
    std::ofstream decision_log;
    if (decision_log_path) {
        decision_log.open(decision_log_path);
        if (!decision_log) {
            std::cerr << "Could not open decision log: " << decision_log_path << '\n';
            return 1;
        }
    }
    try {
        const auto directory = strength ? (model_dir ? std::filesystem::path(model_dir) : find_models(argv[0]))
                                        : std::filesystem::path{};
        return play_match(show_bot_hand, use_search, depth, static_cast<std::size_t>(workers), inference_seconds,
                          decision_log_path ? &decision_log : nullptr, strength, directory, target);
    } catch (const std::exception& error) {
        std::cerr << error.what() << '\n';
        return 1;
    }
}
