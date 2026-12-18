#include "dominoes/computer_player.hpp"

#include <algorithm>
#include <atomic>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <iomanip>
#include <unordered_map>
#include <numeric>
#include <cmath>
#include <mutex>
#include <sstream>
#include <thread>
#include <syncstream>

using namespace dominoes;
namespace fs = std::filesystem;

namespace {

constexpr std::array seats{Seat::first, Seat::second};
constexpr std::array directions{Direction::left, Direction::right, Direction::up, Direction::down};
constexpr unsigned first_salt = 0x319a4c41U;
constexpr unsigned second_salt = 0x6d65b133U;

std::size_t index(Seat seat) { return static_cast<std::size_t>(seat); }
int seat_id(std::optional<Seat> seat) { return seat ? static_cast<int>(*seat) : -1; }

void require(bool condition, const char* message) {
    if (!condition) throw std::runtime_error(message);
}

std::string snapshot(const Game& game) {
    std::ostringstream out;
    out << static_cast<int>(game.phase()) << ' ' << seat_id(game.active_seat())
        << ' ' << seat_id(game.winner());
    for (auto seat : seats) {
        const auto& player = game.player(seat);
        out << ' ' << player.score << ' ' << player.hand.size();
        for (auto tile : player.hand) out << ' ' << tile.id();
    }
    out << ' ' << game.boneyard().size();
    for (auto tile : game.boneyard()) out << ' ' << tile.id();
    const auto& board = game.board();
    out << ' ' << board.score() << ' ' << static_cast<int>(board.shape()) << ' '
        << (board.spinner() ? static_cast<int>(board.spinner()->tile().id()) : -1);
    for (auto direction : directions) {
        const auto& chain = board.chain(direction);
        out << ' ' << chain.size();
        for (auto tile : chain) out << ' ' << tile.tile().id() << ' ' << tile.exposed_pip();
    }
    return out.str();
}

std::string event_fields(const TurnResult& event, int drawn) {
    std::ostringstream out;
    out << seat_id(event.actor) << ' ' << drawn << ' ' << event.play_points << ' '
        << (event.placement ? static_cast<int>(event.placement->tile.id()) : -1) << ' '
        << (event.placement ? static_cast<int>(event.placement->direction) : -1) << ' '
        << (event.round ? static_cast<int>(event.round->reason) : -1) << ' '
        << (event.round ? seat_id(event.round->bonus_recipient) : -1) << ' '
        << (event.round ? event.round->bonus : 0);
    return out.str();
}

int next_draw(const Game& game, const Action& action) {
    return std::holds_alternative<Draw>(action) ? static_cast<int>(game.boneyard().at(0).id()) : -1;
}

void record_game(const fs::path& directory, unsigned seed,
                 const NeuralSearch& model, const WinProbability& table,
                 std::chrono::seconds non_opening_budget, MatchEnd ending) {
    auto output = directory / (std::to_string(seed) + ".txt");
    auto partial = output;
    partial += ".partial";
    std::ofstream out(partial);
    out.exceptions(std::ios::badbit | std::ios::failbit);
    Game game(0, 0, std::nullopt, 250, ending);
    std::mt19937 deals(seed), first_random(seed ^ first_salt), second_random(seed ^ second_salt);
    ComputerPlayer first(game, first_random, seed ^ first_salt, Strength::fast,
                         model, table, nullptr, 1, Seat::first, non_opening_budget);
    ComputerPlayer second(game, second_random, seed ^ second_salt, Strength::fast,
                          model, table, nullptr, 1, Seat::second, non_opening_budget);
    const std::array players{&first, &second};
    using Clock = std::chrono::steady_clock;
    using Seconds = std::chrono::duration<double>;
    Seconds inference{}, openings{}, other_moves{};
    out << "self-play-v1 " << seed << " 250 " << (ending == MatchEnd::immediate ? "immediate" : "finish-round")
        << " 0 0 fast_non_opening_seconds="
        << non_opening_budget.count() << '\n';
    while (!game.winner()) {
        if (game.phase() == Phase::awaiting_deal) {
            auto deal = Domino::all();
            std::shuffle(deal.begin(), deal.end(), deals);
            require(game.deal(deal), "game rejected deal");
            for (auto* player : players) player->start_round();
            out << 'D';
            for (auto tile : deal) out << ' ' << tile.id();
            out << '\t' << snapshot(game) << '\n';
        }
        Action action = PlayHighestDouble{};
        if (auto seat = game.active_seat()) {
            auto& player = *players[index(*seat)];
            if (ending == MatchEnd::immediate) {
                for (const auto& move : game.legal_moves()) {
                    const int points = game.board().place(move.tile, move.direction)->score();
                    if (points % 5 == 0 && points + game.player(*seat).score >= game.target_score()) {
                        action = move;
                        break;
                    }
                }
            }
            if (!std::holds_alternative<Move>(action)) {
                if (player.needs_inference()) {
                    const auto start = Clock::now();
                    player.infer();
                    inference += Clock::now() - start;
                }
                const auto start = Clock::now();
                action = player.choose();
                auto& duration = game.board().size() == 0 ? openings : other_moves;
                duration += Clock::now() - start;
            }
        }

        std::array<std::optional<Game>, 2> before;
        for (auto seat : seats) {
            if (players[index(seat)]->needs_position_before(action)) before[index(seat)] = game;
        }
        const int drawn = next_draw(game, action);
        const auto event = game.apply(action).value();
        if (!event.round && !game.winner()) {
            for (auto seat : seats) players[index(seat)]->observe(event, std::move(before[index(seat)]));
        }
        out << 'A';
        if (auto move = std::get_if<Move>(&action)) {
            out << " move " << move->tile.id() << ' ' << static_cast<int>(move->direction);
        } else if (std::holds_alternative<Draw>(action)) {
            out << " draw";
        } else if (std::holds_alternative<Pass>(action)) {
            out << " pass";
        } else {
            out << " highest-double";
        }
        out << '\t' << event_fields(event, drawn) << '\t' << snapshot(game) << '\n';
    }
    out.close();
    fs::rename(partial, output);
    std::osyncstream(std::cout) << seed << ',' << openings.count() << ',' << other_moves.count()
                                << ',' << inference.count() << '\n' << std::flush_emit;
}

Domino read_tile(std::istream& in) {
    std::size_t id;
    require(static_cast<bool>(in >> id), "missing tile ID");
    return Domino::all().at(id);
}

Action read_action(std::istream& in) {
    std::string name;
    in >> name;
    if (name == "draw") return Draw{};
    if (name == "pass") return Pass{};
    if (name == "highest-double") return PlayHighestDouble{};
    require(name == "move", "unknown action");
    auto tile = read_tile(in);
    std::size_t direction;
    require(static_cast<bool>(in >> direction), "missing direction");
    return Move{tile, directions.at(direction)};
}

struct ReplayCounts {
    int games = 0, deals = 0, actions = 0, draws = 0, passes = 0, support_checks = 0;
};

void replay_game(const fs::path& path, ReplayCounts& counts, std::ostream* candidates, bool early, bool exact, bool midgame, int first_placement, int last_placement, bool choice_placements) {
    std::ifstream file(path);
    std::string version, ending, line;
    unsigned seed;
    int target, first_score, second_score;
    require(static_cast<bool>(file >> version >> seed >> target >> ending >> first_score >> second_score) &&
                version == "self-play-v1" && (ending == "immediate" || ending == "finish-round"), "invalid game header");
    std::getline(file, line);
    Game game(first_score, second_score, std::nullopt, target,
              ending == "finish-round" ? MatchEnd::finish_round : MatchEnd::immediate);
    std::array<std::optional<HandCandidates>, 2> beliefs;
    std::size_t record_index = 0;
    std::array<int, 2> placements{};
    while (std::getline(file, line)) {
        ++record_index;
        const auto tab = line.find('\t');
        require(tab != std::string::npos, "missing recorded state");
        std::istringstream record(line.substr(0, tab));
        char kind;
        require(static_cast<bool>(record >> kind), "missing record type");
        if (kind == 'D') {
            std::vector<Domino> deal;
            for (std::size_t i = 0; i < Domino::tile_count; ++i) deal.push_back(read_tile(record));
            require(game.deal(deal), "replay rejected deal");
            require(snapshot(game) == line.substr(tab + 1), "post-deal state differs");
            for (auto seat : seats) beliefs[index(seat)].emplace(seat, game.player(seat).hand, 7);
            placements.fill(0);
            ++counts.deals;
        } else {
            require(kind == 'A', "unknown record type");
            const auto action = read_action(record);
            std::optional<Game> before_placement;
            if (choice_placements && std::holds_alternative<Move>(action) && (seed + record_index) % 3 == 0) {
                before_placement = game;
            }
            const int drawn = next_draw(game, action);
            const auto event = game.apply(action).value();
            require(event_fields(event, drawn) + '\t' + snapshot(game) == line.substr(tab + 1),
                    "post-action event or state differs");
            ++counts.actions;
            counts.draws += drawn >= 0;
            counts.passes += std::holds_alternative<Pass>(action);
            if (event.actor && event.placement) ++placements[index(*event.actor)];
            if (game.phase() != Phase::playing) continue;
            for (auto seat : seats) {
                auto& belief = beliefs[index(seat)].value();
                belief.observe(game, event);
                TileMask actual = 0;
                for (auto tile : game.player(seats[1 - index(seat)]).hand) actual |= tile_bit(tile);
                require(belief.compatible_position(game, actual, 0).has_value(),
                        "hard evidence eliminated the actual hand");
                ++counts.support_checks;
                if (!candidates || game.active_seat() != seat || !event.actor || event.actor == seat) continue;
                if (early && (!event.placement || placements[index(*event.actor)] > 2 ||
                              std::holds_alternative<PlayHighestDouble>(action))) continue;
                if (first_placement && (!event.placement || placements[index(*event.actor)] < first_placement ||
                                        placements[index(*event.actor)] > last_placement)) continue;
                if (exact && (seed + record_index) % 11 != 0) continue;
                const auto tiles = game.board().size();
                if (midgame && (tiles < 6 || tiles > 12)) continue;
                const auto count = belief.feasible_hand_count();
                if (choice_placements &&
                    (!before_placement || !belief.placement_offers_choice(*before_placement, std::get<Move>(action)))) continue;
                *candidates << seed << ' ' << record_index << ' ' << count << ' ' << actual;
                if (count >= 2 && (early || midgame || first_placement || choice_placements || count <= 200)) {
                    std::mt19937 random;
                    std::seed_seq sample_seed{seed, static_cast<unsigned>(record_index)};
                    random.seed(sample_seed);
                    const auto hands = (early && !exact) || midgame || first_placement || choice_placements
                        ? belief.sample_distinct_hands(game.player(*event.actor).hand, choice_placements ? 128 : 256, random)
                        : belief.feasible_hands();
                    for (const auto& hand : hands) {
                        TileMask candidate = 0;
                        for (auto tile : hand) candidate |= tile_bit(tile);
                        *candidates << ' ' << candidate;
                    }
                }
                *candidates << '\n';
            }
        }
    }
    require(game.winner().has_value(), "record ends before match completion");
    ++counts.games;
}

void benchmark_bayes(const fs::path& models, const fs::path& path, const fs::path& target_file) {
    const NeuralSearch model{ValueOrder((models / "opening.weights").string().c_str()),
                             ValueOrder((models / "specialist.weights").string().c_str()),
                             ValueOrder((models / "late.weights").string().c_str())};
    const WinProbability table((models / "win-probability.txt").string().c_str(), MatchEnd::immediate);
    std::ifstream file(path), targets(target_file);
    require(file.good() && targets.good(), "could not open benchmark inputs");
    std::string line;
    unsigned seed = 0;
    {
        std::getline(file, line);
        std::istringstream header(line);
        std::string format;
        require(static_cast<bool>(header >> format >> seed) && format == "self-play-v1", "invalid game header");
    }
    std::unordered_map<std::size_t, std::vector<TileMask>> selected;
    std::size_t last = 0;
    while (std::getline(targets, line)) {
        std::istringstream row(line);
        unsigned game_seed;
        std::size_t record, count;
        TileMask actual;
        require(static_cast<bool>(row >> game_seed >> record >> count >> actual), "invalid candidates row");
        if (game_seed != seed) continue;
        auto& masks = selected[record];
        for (TileMask mask; row >> mask;) masks.push_back(mask);
        if (masks.empty()) {
            selected.erase(record);
            continue;
        }
        require(masks.front() == actual, "expected actual hand first in sampled list");
        last = std::max(last, record);
    }
    Game game(0, 0, std::nullopt, 250, MatchEnd::immediate);
    std::mt19937 first_random(seed ^ first_salt), second_random(seed ^ second_salt);
    ComputerPlayer first(game, first_random, seed ^ first_salt, Strength::fast, model, table, nullptr, 1, Seat::first);
    ComputerPlayer second(game, second_random, seed ^ second_salt, Strength::fast, model, table);
    const std::array players{&first, &second};
    std::cout << std::setprecision(12);
    std::vector<std::string> records;
    while (std::getline(file, line)) records.push_back(line);
    std::size_t last_in_round = 0;
    for (std::size_t record = 1; record <= last && record <= records.size(); ++record) {
        const auto& entry = records[record - 1];
        std::istringstream input(entry.substr(0, entry.find('\t')));
        char kind;
        input >> kind;
        if (kind == 'D') {
            std::vector<Domino> deal;
            for (std::size_t i = 0; i < Domino::tile_count; ++i) deal.push_back(read_tile(input));
            require(game.deal(deal), "benchmark rejected deal");
            for (auto* player : players) player->start_round();
            last_in_round = 0;
            for (std::size_t i = record; i < records.size() && !records[i].starts_with("D "); ++i) {
                if (selected.contains(i + 1)) last_in_round = i + 1;
            }
            continue;
        }
        require(kind == 'A', "unknown benchmark record");
        const auto action = read_action(input);
        if (record > last_in_round) {
            require(game.apply(action).has_value(), "benchmark rejected action");
            continue;
        }
        std::array<std::optional<Game>, 2> before;
        for (auto seat : seats) {
            if (players[index(seat)]->needs_position_before(action)) before[index(seat)] = game;
        }
        const auto event = game.apply(action).value();
        if (event.round || game.winner()) continue;
        for (auto seat : seats) players[index(seat)]->observe(event, std::move(before[index(seat)]));
        if (const auto next = game.active_seat()) {
            auto& player = *players[index(*next)];
            player.update_hand_belief();
            if (const auto it = selected.find(record); it != selected.end()) {
                const auto raw = player.hand_weights();
                const std::unordered_map<TileMask, double> weights(raw.begin(), raw.end());
                const auto& masks = it->second;
                const double total = std::accumulate(raw.begin(), raw.end(), 0.0,
                    [](double sum, const auto& item) { return sum + item.second; });
                std::vector<SearchSample> samples;
                for (auto mask : masks) {
                    SearchSample sample{{}, {}, weights.at(mask)};
                    for (auto tile : Domino::all()) {
                        if (mask & tile_bit(tile)) sample.opponent_hand.push_back(tile);
                    }
                    samples.push_back(std::move(sample));
                }
                const double persistent_loss = std::log(total / samples.front().weight);
                const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(2);
                const auto report = player.reweight_backlog(samples, deadline);
                const double sampled_total = std::accumulate(samples.begin(), samples.end(), 0.0,
                    [](double sum, const auto& sample) { return sum + sample.weight; });
                std::cout << seed << ' ' << record << ' ' << raw.size() << ' ' << persistent_loss
                          << ' ' << std::log(sampled_total / samples.front().weight)
                          << ' ' << report.moves_checked << ' ' << report.downweighted
                          << ' ' << report.timed_out << '\n';
                selected.erase(it);
            }
        }
    }
    require(selected.empty(), "some Bayes benchmark records were not evaluated");
}

}  // namespace

int main(int argc, char** argv) try {
    if (argc == 5 && std::string_view(argv[1]) == "bayes") {
        benchmark_bayes(argv[2], argv[3], argv[4]);
        return 0;
    }
    if (argc >= 3 && argc <= 5 && std::string_view(argv[1]) == "replay") {
        const std::string_view mode = argc == 5 ? argv[4] : "";
        const bool exact = mode == "--early-exact";
        const bool early = mode == "--early" || exact;
        const bool midgame = mode == "--midgame";
        const int first_placement = mode == "--third-fourth" ? 3 : mode == "--fifth-eighth" ? 5 : 0;
        const int last_placement = first_placement == 3 ? 4 : 8;
        const bool choice_placements = mode == "--choice-placements";
        require(argc < 5 || early || midgame || first_placement || choice_placements,
                "unknown replay candidate filter");
        std::ofstream candidates;
        if (argc >= 4) {
            candidates.exceptions(std::ios::badbit | std::ios::failbit);
            candidates.open(argv[3]);
        }
        ReplayCounts counts;
        for (const auto& entry : fs::directory_iterator(argv[2])) {
            if (entry.path().extension() != ".txt") continue;
            try {
                replay_game(entry.path(), counts, argc >= 4 ? &candidates : nullptr, early, exact, midgame, first_placement, last_placement, choice_placements);
            } catch (const std::exception& error) {
                throw std::runtime_error(entry.path().string() + ": " + error.what());
            }
        }
        require(counts.games > 0, "no complete games to replay");
        std::cout << counts.games << " games, " << counts.deals << " deals, " << counts.actions
                  << " actions (" << counts.draws << " draws, " << counts.passes << " passes), "
                  << counts.support_checks << " successful hand-support checks\n";
        return 0;
    }
    if ((argc < 7 || argc > 9) || std::string_view(argv[1]) != "record") {
        std::cerr << "Usage: dominoes_self_play record MODEL_DIR OUTPUT_DIR GAMES FIRST_SEED WORKERS [NON_OPENING_SECONDS [immediate|finish-round]]\n"
                     "       dominoes_self_play replay OUTPUT_DIR [CANDIDATES_FILE [--early|--early-exact|--midgame|--third-fourth|--fifth-eighth|--choice-placements]]\n"
                     "       dominoes_self_play bayes MODEL_DIR GAME_FILE SAMPLED_CANDIDATES\n";
        return 1;
    }
    const fs::path models = argv[2], output = argv[3];
    const int games = std::stoi(argv[4]), workers = std::stoi(argv[6]);
    const auto first_seed = std::stoul(argv[5]);
    const int non_opening_seconds = argc >= 8 ? std::stoi(argv[7]) : 2;
    const std::string_view rule = argc == 9 ? argv[8] : "immediate";
    require(rule == "immediate" || rule == "finish-round", "unknown match ending rule");
    const auto ending = rule == "finish-round" ? MatchEnd::finish_round : MatchEnd::immediate;
    require(non_opening_seconds > 0, "non-opening seconds must be positive");
    require(games > 0 && workers > 0, "games and workers must be positive");
    const NeuralSearch model{ValueOrder((models / "opening.weights").string().c_str()),
                             ValueOrder((models / "specialist.weights").string().c_str()),
                             ValueOrder((models / "late.weights").string().c_str())};
    const WinProbability table((models / "win-probability.txt").string().c_str(), ending);
    require(fs::create_directory(output), "output directory already exists");

    std::cout << "seed,opening_search_seconds,other_search_seconds,inference_seconds\n" << std::flush;
    std::atomic<int> next{0};
    std::mutex error_mutex;
    std::exception_ptr failure;
    {
        std::vector<std::jthread> pool;
        for (int worker = 0; worker < std::min(workers, games); ++worker) {
            pool.emplace_back([&] {
                try {
                    for (int i = next.fetch_add(1); i < games; i = next.fetch_add(1)) {
                        record_game(output, static_cast<unsigned>(first_seed + i), model, table,
                                    std::chrono::seconds(non_opening_seconds), ending);
                    }
                } catch (...) {
                    next.store(games);
                    std::lock_guard lock(error_mutex);
                    if (!failure) failure = std::current_exception();
                }
            });
        }
    }
    if (failure) std::rethrow_exception(failure);
    return 0;
} catch (const std::exception& error) {
    std::cerr << error.what() << '\n';
    return 1;
}
