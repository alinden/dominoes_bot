"""Fit a symmetric round-boundary win-probability table from deal triplets."""

import argparse
import csv
import json
from collections import defaultdict
from itertools import product
from pathlib import Path

import numpy as np


GRID = np.array([0, 35, 75, 105, 125, 145])
SIZE = len(GRID) ** 2
MODES = ("first", "second", "highest_double")


def read_games(path):
    games = defaultdict(dict)
    with path.open(newline="") as source:
        for row in csv.DictReader(source):
            key = tuple(int(row[k]) for k in ("first_start", "second_start", "seed"))
            opener = int(row["opener"])
            if opener in games[key]:
                raise ValueError(f"Duplicate opener in deal {key}")
            games[key][opener] = float(int(row["winner"]) == 0)
    return games


def interpolation(a, b):
    def axis(score):
        upper = min(int(np.searchsorted(GRID, score, side="right")), len(GRID) - 1)
        lower = upper - 1
        weight = (score - GRID[lower]) / (GRID[upper] - GRID[lower])
        return ((lower, 1 - weight), (upper, weight))

    weights = np.zeros(SIZE)
    for (i, x), (j, y) in product(axis(a), axis(b)):
        weights[i * len(GRID) + j] = x * y
    return weights


def design(a, b, opener):
    zero = np.zeros(SIZE)
    if opener == 0:
        return np.concatenate((interpolation(a, b), zero))
    if opener == 1:
        return np.concatenate((-interpolation(b, a), zero))
    return np.concatenate((zero, (interpolation(a, b) - interpolation(b, a)) / 2))


def smoothness():
    size = len(GRID)
    basis = np.eye(SIZE).reshape(size, size, SIZE)
    rows = []
    for axis in (basis, basis.transpose(1, 0, 2)):
        slopes = np.diff(axis, axis=0) * (30.0 / np.diff(GRID))[:, None, None]
        rows.extend(np.diff(slopes, axis=0).reshape(-1, SIZE))
    diff = np.array(rows)
    unit = diff.T @ diff
    zero = np.zeros_like(unit)
    return np.block([[unit, zero], [zero, unit]])


def sigmoid(logit):
    return 1 / (1 + np.exp(-np.clip(logit, -40, 40)))


def fit(x, wins, totals, penalty):
    beta = np.zeros(x.shape[1])
    for _ in range(30):
        probability = sigmoid(x @ beta)
        gradient = x.T @ (totals * probability - wins) + penalty @ beta
        weights = totals * probability * (1 - probability)
        step = np.linalg.solve(x.T @ (weights[:, None] * x) + penalty, gradient)
        beta -= step
        if np.max(np.abs(step)) < 1e-7:
            break
    return beta


def losses(probability, wins, totals):
    p = np.clip(probability, 1e-10, 1 - 1e-10)
    return {
        "brier": float(np.sum(wins * (1 - p) ** 2 + (totals - wins) * p**2) / totals.sum()),
        "log_loss": float(-np.sum(wins * np.log(p) + (totals - wins) * np.log1p(-p)) / totals.sum()),
    }


def aggregate(groups):
    return (
        np.concatenate([rows.sum(axis=0) for rows in groups]),
        np.repeat([len(rows) for rows in groups], 3),
    )


def old_probability(a, b, opener):
    bonus = (10, -10, 0)[opener]
    return (1 + np.tanh((a - b + bonus) / max(30, 150 - max(a, b)))) / 2


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("games", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--pilot", type=Path)
    parser.add_argument("--extra", type=Path, action="append", default=[],
                        help="include additional complete deal triplets, including off-grid scores")
    args = parser.parse_args()
    grid_cells = {(int(a), int(b)) for a, b in product(GRID, repeat=2) if a >= b}
    deals = read_games(args.games)
    for path in args.extra:
        extra = read_games(path)
        if deals.keys() & extra.keys():
            raise ValueError(f"Duplicate deal in {path}")
        deals.update(extra)
    grouped = defaultdict(list)
    for (a, b, _), games in sorted(deals.items()):
        if set(games) != {0, 1, 2}:
            raise ValueError(f"Incomplete triplet at {a}-{b}")
        grouped[a, b].append([games[i] for i in range(3)])
    if not grid_cells <= grouped.keys():
        raise ValueError("Expected all 21 grid score pairs")
    if any(not 0 <= b <= a <= 145 or a % 5 or b % 5 for a, b in grouped):
        raise ValueError("Expected nonterminal ordered scores in five-point increments")
    cells = sorted(grouped)
    groups = [np.array(grouped[cell]) for cell in cells]
    x = np.array([design(a, b, i) for a, b in cells for i in range(3)])
    baseline = np.array([old_probability(a, b, i) for a, b in cells for i in range(3)])
    curve = smoothness()
    ridge = np.eye(2 * SIZE) * 0.05
    rng = np.random.default_rng(613)
    train, test = [], []
    for cell, rows in zip(cells, groups):
        # Keep the original grid split when adding off-grid observations.
        split_rng = rng if cell in grid_cells else np.random.default_rng(613 + cell[0] * 150 + cell[1])
        shuffled = rows[split_rng.permutation(len(rows))]
        test_size = len(rows) // 5
        train.append(shuffled[test_size:])
        test.append(shuffled[:test_size])
    wins, totals = aggregate(train)
    test_wins, test_totals = aggregate(test)
    cv = []
    for strength in (0.25, 1, 4, 16, 64, 256):
        penalty = strength * curve + ridge
        predictions = np.zeros(len(x))
        for i in range(len(cells)):
            holdout = np.arange(len(x)) // 3 == i
            beta = fit(x[~holdout], wins[~holdout], totals[~holdout], penalty)
            predictions[holdout] = sigmoid(x[holdout] @ beta)
        cv.append((strength, losses(predictions, wins, totals)))
    strength, cv_loss = min(cv, key=lambda result: result[1]["log_loss"])
    penalty = strength * curve + ridge
    held_out = losses(sigmoid(x @ fit(x, wins, totals, penalty)), test_wins, test_totals)
    all_wins, all_totals = aggregate(groups)
    beta = fit(x, all_wins, all_totals, penalty)
    scores = list(range(0, 150, 5))
    table_x = np.array([design(a, b, opener) for opener in range(3) for a, b in product(scores, repeat=2)])
    predictions = sigmoid(table_x @ beta).reshape(3, len(scores), len(scores))
    if not np.allclose(predictions[0], 1 - predictions[1].T) or not np.allclose(
        predictions[2], 1 - predictions[2].T
    ):
        raise ValueError("Player symmetry failed")
    args.output.mkdir(parents=True, exist_ok=True)
    (args.output / "table.json").write_text(json.dumps({
        "scores": scores,
        "higher_ties_use": 145,
        "probability_first_player_wins": dict(zip(MODES, predictions.round(8).tolist())),
    }, indent=2) + "\n")
    np.savetxt(args.output / "table.txt", predictions.reshape(3 * len(scores), len(scores)), fmt="%.8f")

    sampled = []
    for _ in range(300):
        wins, totals = aggregate([rows[rng.integers(len(rows), size=len(rows))] for rows in groups])
        sampled.append(fit(x, wins, totals, penalty))
    boots = sigmoid(np.asarray(sampled) @ x.T)
    opening_effect = boots[:, ::3] - boots[:, 1::3]
    interval = lambda data: np.quantile(data, [.025, .975], axis=0).T
    cells_report = [
        {"scores": cell, "deals": len(rows), "observed": rows.mean(axis=0).tolist(),
         "fitted": sigmoid(x[3*i:3*i+3] @ beta).tolist(),
         "fitted_intervals": interval(boots[:, 3*i:3*i+3]).tolist(),
         "opening_effect_interval": interval(opening_effect[:, i]).tolist()}
        for i, (cell, rows) in enumerate(zip(cells, groups))
    ]
    pilot = defaultdict(list)
    if args.pilot:
        for (a, b, _), games in read_games(args.pilot).items():
            if (a, b) not in grid_cells:
                for opener, value in games.items():
                    pilot[a, b, opener].append(value)
    pilot_report = [
        {"scores": [a, b], "opener": MODES[i], "deals": len(observed),
         "observed": float(np.mean(observed)), "fitted": float(sigmoid(design(a, b, i) @ beta)),
         "old": float(old_probability(a, b, i))}
        for (a, b, i), observed in sorted(pilot.items())
    ]
    report = {
        "deals": len(deals), "games": int(all_totals.sum()), "smoothing": strength,
        "score_pair_holdout": cv_loss, "score_pair_holdout_old": losses(baseline, aggregate(train)[0], aggregate(train)[1]),
        "deal_holdout": held_out, "deal_holdout_old": losses(baseline, test_wins, test_totals),
        "cells": cells_report, "pilot_outside_grid": pilot_report,
        "monotonicity": {
            "own_score_decreases": int((np.diff(predictions, axis=1) < -1e-8).sum()),
            "opponent_score_increases": int((np.diff(predictions, axis=2) > 1e-8).sum()),
        },
    }
    (args.output / "report.json").write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
