#include "dominoes/game.hpp"
#include "dominoes/score_projection.hpp"
#include "dominoes/win_probability.hpp"

#include <algorithm>
#include <cmath>
#include <iostream>
#include <numeric>
#include <random>
#include <stdexcept>
#include <sstream>

using namespace dominoes;

namespace {

void check(bool condition, const char* message) {
    if (!condition) {
        throw std::runtime_error(message);
    }
}

Seat opponent(Seat seat) {
    return seat == Seat::first ? Seat::second : Seat::first;
}

void check_immediate_finish() {
    auto tiles = Domino::all();
    std::swap(tiles[7], tiles[20]);
    for (int start : {235, 240, 245}) {
        Game game(100, start, std::nullopt, 250, MatchEnd::immediate);
        check(game.deal(tiles), "accept the immediate-finish deal");
        const auto result = game.apply(PlayHighestDouble{}).value();
        check(result.play_points == 10 && !result.round, "the opening scores without a settlement");
        check(game.player(Seat::second).score == start + 10, "award the board points");
        if (start >= 240) {
            check(game.winner() == Seat::second && game.legal_actions().empty() &&
                      !game.deal(tiles), "an exact hit or overshoot ends the game immediately");
        } else {
            check(game.active_seat() == Seat::first, "a score below target continues the round");
        }
    }
}

void check_opening_and_draws() {
    auto tiles = Domino::all();
    std::stable_partition(tiles.begin(), tiles.end(), [](Domino tile) {
        return !tile.is_double();
    });
    Game game;
    check(game.deal(tiles), "accept a complete deal without doubles in the hands");
    check(!game.apply(Draw{}), "ordinary play waits for the opening double");
    check(!game.apply(PlayHighestDouble{}).value().actor, "no double requests a redeal");
    check(game.phase() == Phase::awaiting_deal, "the caller supplies the next deal");

    tiles = Domino::all();
    std::swap(tiles[7], tiles[20]); // Seat two has [5,5], the highest dealt double.
    auto invalid = tiles;
    invalid.back() = invalid.front();
    check(!game.deal(invalid) && game.phase() == Phase::awaiting_deal,
          "a duplicate tile rejects the deal without starting a round");
    check(game.deal(tiles), "accept the replacement deal");
    const auto opening = game.apply(PlayHighestDouble{}).value();
    check(opening.actor == Seat::second && opening.placement->tile == Domino(5, 5),
          "the highest double opens, including when held by seat two");
    check(opening.play_points == 10 && game.active_seat() == Seat::first,
          "the opener scores and the other seat takes the turn");
    check(!game.apply(Pass{}) && !game.apply(Move{{5, 0}, Direction::left}),
          "reject passing with a boneyard and playing a tile outside the hand");

    Game batched = game;
    batched.apply_search_draws(2);
    for (const auto expected : {Domino(4, 4), Domino(5, 0)}) {
        check(game.legal_actions().size() == 1 &&
                  std::holds_alternative<Draw>(game.legal_actions().front()),
              "draw is the only action until a tile fits");
        const auto hand_size = game.player(Seat::first).hand.size();
        Game simulated = game;
        const auto simulation = simulated.apply(Draw{}, DrawEvidence::omit).value();
        const auto draw = game.apply(Draw{}).value();
        check(draw.pre_draw_hand_size == hand_size && draw.pre_draw_playable_tiles.size() == 6,
              "draw evidence describes the position before drawing");
        check(game.active_seat() == Seat::first && game.player(Seat::first).hand.front() == expected,
              "each draw prepends the next tile and preserves the turn");
        check(!simulation.pre_draw_hand_size && simulation.pre_draw_playable_tiles.empty() &&
                  simulation.actor == draw.actor && simulated.active_seat() == game.active_seat() &&
                  simulated.player(Seat::first).hand == game.player(Seat::first).hand &&
                  simulated.boneyard() == game.boneyard() && simulated.legal_moves() == game.legal_moves(),
              "omitting draw evidence preserves the resulting position and legal moves");
    }
    check(batched.player(Seat::first).hand == game.player(Seat::first).hand &&
              batched.boneyard() == game.boneyard() && batched.active_seat() == game.active_seat(),
          "a batched draw preserves repeated draws' hand order, boneyard, and active seat");
    check(game.legal_moves().size() == 4 && game.legal_actions().size() == 1,
          "the spinner accepts all four directions and canonicalizes to one");
    check(!game.apply(Draw{}), "drawing is illegal when a placement is available");
    check(game.apply(Move{{5, 0}, Direction::down}).has_value(),
          "a legal noncanonical direction can still be played");
}

void check_zero_spinner_equivalence() {
    auto tiles = Domino::all();
    const std::array first{Domino(0, 0), Domino(3, 2), Domino(4, 0)};
    const std::array second{Domino(3, 0), Domino(2, 0), Domino(6, 0)};
    for (std::size_t i = 0; i < first.size(); ++i) {
        std::iter_swap(tiles.begin() + i, std::ranges::find(tiles, first[i]));
        std::iter_swap(tiles.begin() + 7 + i, std::ranges::find(tiles, second[i]));
    }
    Game game(0, 0, Seat::first);
    check(game.deal(tiles), "deal the zero-spinner example");
    for (auto tile : {Domino(0, 0), Domino(3, 0), Domino(3, 2), Domino(2, 0)}) {
        check(game.apply(Move{tile, Direction::left}).has_value(), "build one arm ending in zero");
    }
    const Move take_bare_side{{4, 0}, Direction::right};
    const Move extend_arm{{4, 0}, Direction::left};
    check(game.canonical_move(take_bare_side) == extend_arm,
          "opening the zero spinner's second main arm adds only equivalent zero ends");
    Game tee = game;
    check(tee.apply(extend_arm).has_value(), "extend the original arm");
    check(game.apply(take_bare_side).has_value(), "open the spinner's second main arm");
    check(tee.board().shape() == BoardShape::tee && game.board().shape() == BoardShape::cross,
          "the equivalent plays produce different physical layouts");

    const Move representative{{6, 0}, Direction::left};
    const auto physical = game.legal_moves();
    const auto actions = game.legal_actions();
    const auto includes = [&](Move move) {
        return std::ranges::any_of(actions, [&](const Action& action) {
            const auto* placement = std::get_if<Move>(&action);
            return placement && *placement == move;
        });
    };
    check(includes(representative), "search keeps a representative for the zero ends");
    for (auto direction : {Direction::left, Direction::up, Direction::down}) {
        const Move move{{6, 0}, direction};
        check(std::ranges::find(physical, move) != physical.end() &&
                  game.canonical_move(move) == representative &&
                  (move == representative || !includes(move)),
              "occupied and bare zero ends share one search action");
        Game copy = game;
        check(copy.apply(move).has_value() && copy.board().score() == 10,
              "all physical placements remain legal and have the same board score");
    }
    check(tee.apply(Move{{6, 0}, Direction::right}).has_value() && tee.board().score() == 10 &&
              tee.board().shape() == BoardShape::cross,
          "the same zero reply opens the spinner in the tee layout and scores equally");
}

void check_250_target() {
    auto tiles = Domino::all();
    std::swap(tiles[7], tiles[20]);
    Game game(100, 240, std::nullopt, 250);
    check(game.deal(tiles), "accept a 250-point deal");
    const auto opening = game.apply(PlayHighestDouble{}).value();
    check(opening.play_points == 10 && game.player(Seat::second).score == 250 &&
              game.phase() == Phase::playing && !game.winner(),
          "reaching exactly 250 mid-round must leave play active");

    Game tied(255, 255, Seat::first, 250);
    check(tied.deal(tiles) && tied.active_seat() == Seat::first && !tied.winner(),
          "a tie above 250 can start another round");
    check(project_scores_to_150(215, 160, 250) == std::array{115.0, 60.0},
          "near the finish, share the same points-remaining features");
    check(project_scores_to_150(80, 30, 250) == std::array{50.0 * (150.0 / 220.0), 0.0},
          "earlier scores project into the existing feature range");
}

void check_250_calibration() {
    std::stringstream values;
    for (int cell = 0; cell < 3 * 30 * 30; ++cell) values << "0.5 ";
    const WinProbability probability(values);
    constexpr std::array expected{0.785, 0.640, 0.715};
    for (std::size_t opener = 0; opener < expected.size(); ++opener) {
        const double score = probability.estimate(100, 50, 250, opener);
        check(std::abs((score + 1) / 2 - expected[opener]) < 1e-12, "use the observed calibration point");
        check(std::abs(probability.estimate(50, 100, 250, opener == 2 ? 2 : 1 - opener) + score) < 1e-12,
              "mirror the calibration when the seats swap");
        check(probability.estimate(0, 0, 250, opener) == 0 &&
                  probability.estimate(150, 100, 250, opener) == 0 &&
                  probability.estimate(100, 50, 150, opener) == 0,
              "keep even scores, direct mappings, and 150-point games unchanged");
        check(std::abs(probability.estimate(125, 75, 250, opener) - score / 2) < 1e-12,
              "taper the correction into nearby score pairs");
    }
}

int remaining_pips(const Game& game, Seat seat) {
    const auto& hand = game.player(seat).hand;
    return std::accumulate(hand.begin(), hand.end(), 0,
                           [](int total, Domino tile) { return total + tile.pip_total(); });
}

void check_complete_matches(int target) {
    std::mt19937 random(12345);
    bool saw_lock = false;
    bool saw_dominoes = false;
    bool saw_mid_round_threshold = false;
    for (int match = 0; match < 20; ++match) {
        Game game(0, 0, std::nullopt, target);
        std::optional<Seat> next_opener;
        bool previous_pass = false;
        for (int turn = 0; turn < 2000 && !game.winner(); ++turn) {
            if (game.phase() == Phase::awaiting_deal) {
                auto tiles = Domino::all();
                for (std::size_t size = tiles.size(); size > 1; --size) {
                    std::swap(tiles[size - 1], tiles[random() % size]);
                }
                check(game.deal(tiles), "accept a shuffled full deal");
                check(game.active_seat() == next_opener, "the round result selects the next opener");
                previous_pass = false;
            }
            const auto actions = game.legal_actions();
            check(!actions.empty(), "every live turn has an action");
            const auto& action = actions[random() % actions.size()];
            const bool pass = std::holds_alternative<Pass>(action);
            const auto result = game.apply(action).value();
            const int first = game.player(Seat::first).score;
            const int second = game.player(Seat::second).score;
            if (result.round) {
                const bool locked = result.round->reason == RoundEnd::locked;
                saw_lock |= locked;
                saw_dominoes |= !locked;
                check(locked == (pass && previous_pass), "only consecutive passes lock a round");
                const auto actor = *result.actor;
                const int opponent_pips = remaining_pips(game, opponent(actor));
                const int difference = opponent_pips - remaining_pips(game, actor);
                const int pips = locked ? std::abs(difference) : opponent_pips;
                const int bonus = static_cast<int>(std::round(pips / 5.0)) * 5;
                const auto recipient = locked && difference < 0 ? opponent(actor) : actor;
                check(result.round->bonus == bonus &&
                          result.round->bonus_recipient == (bonus ? std::optional{recipient} : std::nullopt),
                      "round settlement awards the rounded bonus to the correct seat");
                const bool finished = std::max(first, second) >= target && first != second;
                check(game.phase() == (finished ? Phase::match_complete : Phase::awaiting_deal),
                      "a settled score of at least the target and a lead wins the match");
                next_opener = locked ? std::nullopt : std::optional{actor};
            } else {
                check(!(pass && previous_pass), "the second consecutive pass must end the round");
                saw_mid_round_threshold |= std::max(first, second) >= target;
                check(!game.winner(), "crossing the target during play does not end the match");
            }
            check(game.board().size() + game.boneyard().size() + game.player(Seat::first).hand.size() +
                      game.player(Seat::second).hand.size() == Domino::tile_count,
                  "the engine accounts for all 28 tiles");
            previous_pass = pass;
        }
        check(game.winner().has_value(), "the headless runner completes a match");
        check(!game.deal(Domino::all()) && !game.apply(Pass{}), "a completed match rejects actions");
    }
    check(saw_lock && saw_dominoes && saw_mid_round_threshold,
          "replays exercise both round endings and the mid-round scoring threshold");
}

}  // namespace

int main() {
    try {
        check_opening_and_draws();
        check_zero_spinner_equivalence();
        check_immediate_finish();
        check_250_target();
        check_250_calibration();
        check_complete_matches(150);
        check_complete_matches(200);
        check_complete_matches(250);
    } catch (const std::exception& error) {
        std::cerr << error.what() << '\n';
        return 1;
    }
}
