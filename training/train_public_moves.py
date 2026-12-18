"""Fit a public-state move scorer on replayed teacher labels for 250 Standard."""
import argparse
from collections import defaultdict
import csv
import json
from pathlib import Path
import random

import numpy as np
import torch
from torch import nn

from train_hand_inference import TILES, action_feature, snapshot


def load_targets(paths, opening_only=False):
    targets = defaultdict(lambda: defaultdict(lambda: defaultdict(lambda: [0., 0.])))
    for path in paths:
        with path.open() as file:
            for row in csv.DictReader(file):
                if int(row["depth"]) != 23 or (opening_only and row["tiles"] != "0"):
                    continue
                key = int(row["seed"]), int(row["record"])
                move = int(row["tile"]), int(row["direction"])
                total = targets[key][int(row["tiles"])][move]
                weight = float(row["weight"])
                total[0] += weight * float(row["score"])
                total[1] += weight
    return targets


def board_ends(values):
    offset = 3
    for _ in range(2):
        offset += 2 + values[offset + 1]
    yard = values[offset]
    shape, spinner = values[offset + yard + 2:offset + yard + 4]
    offset += yard + 4
    arms = []
    for _ in range(4):
        size = values[offset]
        arms.append(list(zip(values[offset+1:offset+1+2*size:2], values[offset+2:offset+1+2*size:2])))
        offset += 1 + 2 * size
    return shape, spinner, arms


def immediate_points(board, move):
    shape, spinner, arms = board
    tile, direction = move
    high, low = TILES[tile]
    total = high + low

    def end_score(end, reverse=False):
        tile_id, pip = end
        a, b = TILES[tile_id]
        return a + b if a == b else a + b - pip if reverse else pip

    if shape == 0:
        score = total
    elif shape == 1:
        first, last = arms[0][0], arms[0][-1]
        pip = first[1] if direction == 0 else sum(TILES[last[0]]) - last[1]
        other = end_score(last, True) if direction == 0 else end_score(first)
        score = other + (total if high == low else total - pip)
    else:
        spinner_pip = TILES[spinner][0]
        arm = arms[direction]
        pip = arm[0][1] if arm else spinner_pip
        placed = total if high == low else total - pip
        if shape == 2:
            score = 2 * spinner_pip + placed
        elif shape == 3:
            score = (2 * spinner_pip if direction == 0 else end_score(arms[0][0])) + placed
        else:
            score = placed + sum(end_score(a[0]) for i, a in enumerate(arms) if a and i != direction)
    return score if score % 5 == 0 else 0


def dataset(games, targets, synthetic_files=()):
    synthetic = {}
    for path in synthetic_files:
        with path.open() as file:
            for line in file:
                seed, own, opponent, mask = map(int, line.split())
                if seed in synthetic:
                    raise ValueError(f"Duplicate synthetic opening ID {seed}")
                hand = [tile for tile in range(28) if mask & (1 << tile)]
                unknown = [tile for tile in range(28) if not mask & (1 << tile)]
                if len(hand) != 7:
                    raise ValueError(f"Invalid synthetic opening hand {seed}")
                synthetic[seed] = [2, 0, -1, own, 7, *hand, opponent, 7, *unknown[:7],
                                   14, *unknown[7:], 0, 0, -1, 0, 0, 0, 0]
    by_seed = defaultdict(dict)
    for (seed, record), counts in targets.items():
        if len(counts) != 1:
            raise ValueError(f"Inconsistent tile count for {seed}/{record}")
        tiles, moves = next(iter(counts.items()))
        if len(moves) >= 2:
            by_seed[seed][record] = tiles, moves
    rows = []
    for seed, records in sorted(by_seed.items()):
        history = [[], []]
        before = None
        if seed in synthetic:
            trajectory = ["D synthetic\t" + " ".join(map(str, synthetic[seed]))]
        else:
            with (games / f"{seed}.txt").open() as game:
                next(game)
                trajectory = game.readlines()
        for record, line in enumerate(trajectory, 1):
            fields = line.split("\t")
            after = list(map(int, fields[-1].split()))
            if fields[0].startswith("D "):
                history = [[], []]
            elif after[0] == 2:
                event = list(map(int, fields[1].split()))
                for seat in range(2):
                    history[seat].append(action_feature(before, event, fields[0].split()[1], seat)[108:])
            before = after
            if record not in records:
                continue
            tiles, moves = records[record]
            seat = after[1]
            context = snapshot(after, seat)
            board = board_ends(after)
            events = np.zeros((8, 40), dtype=np.float32)
            for index, event in enumerate(reversed(history[seat][-8:])):
                events[index] = event
            features, labels, points = [], [], []
            for (tile, direction), (total, weight) in moves.items():
                action = np.zeros(32, dtype=np.float32)
                action[tile] = action[28 + direction] = 1
                score = immediate_points(board, (tile, direction))
                features.append(np.concatenate((context, events.ravel(), action, [score / 30])))
                labels.append(0.5 * (1 + total / weight))
                points.append(score)
            rows.append((seed, record, tiles, np.asarray(features, dtype=np.float32), labels, points))
            if record == max(records):
                break
    return rows


def evaluate(rows, predict, thresholds=()):
    gaps, actions, correct = [], 0, 0
    for _, _, _, features, labels, points in rows:
        scores = np.asarray(predict(features, points))
        truth = np.asarray(labels)
        gap = float(truth.max() - truth[scores.argmax()])
        gaps.append(gap)
        actions += len(truth)
        correct += gap <= 1e-8
    result = {"positions": len(rows), "moves": actions, "top_move": correct / len(rows),
              "mean_regret_pp": 100 * float(np.mean(gaps)), "pruning": {}}
    for cut in thresholds:
        pruned = misses = material = 0
        for _, _, _, features, labels, points in rows:
            scores = np.asarray(predict(features, points))
            keep = scores >= scores.max() - cut
            truth = np.asarray(labels)
            regret = truth.max() - truth[keep].max()
            pruned += int((~keep).sum())
            misses += int(regret > 1e-8)
            material += int(regret > .02)
        result["pruning"][round(cut * 100)] = {
            "pruned_moves": pruned, "best_move_excluded": misses, "lost_over_2pp": material}
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("games", type=Path)
    parser.add_argument("labels", type=Path, nargs="+")
    parser.add_argument("--split-from", type=Path)
    parser.add_argument("--synthetic-openings", type=Path, nargs="+", default=[])
    parser.add_argument("--opening-only", action="store_true")
    parser.add_argument("--layers", type=int, default=1)
    parser.add_argument("--width", type=int, nargs="+", default=[64])
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    torch.set_num_threads(2)
    rows = dataset(args.games, load_targets(args.labels, args.opening_only), args.synthetic_openings)
    seeds = sorted({r[0] for r in rows})
    random.Random(91083).shuffle(seeds)
    n = len(seeds) // 5
    validation, test = set(seeds[:n]), set(seeds[n:2*n])
    opening_benchmark = set()
    synthetic_opening_test = set()
    if args.split_from:
        previous = json.loads(args.split_from.read_text())
        validation, test = set(previous["validation_seeds"]), set(previous["test_seeds"])
        opening_benchmark = set(previous.get("opening_benchmark_seeds", []))
        synthetic_opening_test = set(previous.get("synthetic_opening_test_seeds", []))
        if args.opening_only:
            validation.intersection_update(seeds)
            test.intersection_update(seeds)
        if not validation or not test or not (validation | test) <= set(seeds) or validation & test or not (opening_benchmark | synthetic_opening_test) <= test:
            raise ValueError("Invalid fixed validation and test seeds")
    train = [r for r in rows if r[0] not in validation | test]
    validation_rows = [r for r in rows if r[0] in validation]
    test_rows = [r for r in rows if r[0] in test]
    inputs = torch.from_numpy(np.concatenate([r[3] for r in train]))
    labels = torch.tensor(np.concatenate([r[4] for r in train]), dtype=torch.float32)
    if args.layers < 1:
        parser.error("Need at least one hidden layer")
    if len(set(args.width)) != len(args.width) or min(args.width) <= 0:
        parser.error("Widths must be distinct positive integers")
    for width in args.width:
        output_dir = args.output if len(args.width) == 1 else args.output / f"width-{width}"
        train_model(width, args.layers, output_dir, inputs, labels, train, validation_rows, test_rows,
                    validation, test, opening_benchmark, synthetic_opening_test)


def train_model(width, layers, output_dir, inputs, labels, train, validation_rows, test_rows,
                validation, test, opening_benchmark, synthetic_opening_test):
    torch.manual_seed(91083)
    print(f"Training {layers}x{width} on {len(train)} positions", flush=True)
    modules = [nn.Linear(inputs.shape[1], width), nn.ReLU()]
    for _ in range(layers - 1):
        modules.extend((nn.Linear(width, width), nn.ReLU()))
    model = nn.Sequential(*modules, nn.Linear(width, 1), nn.Sigmoid())
    optimizer = torch.optim.AdamW(model.parameters(), lr=.002)
    best_loss = float("inf")
    output_dir.mkdir(parents=True, exist_ok=False)
    with (output_dir / "epochs.csv").open("w") as log:
        print("epoch,train_mse,validation_mse", file=log)
        for epoch in range(1, 81):
            model.train()
            for batch in torch.randperm(len(inputs)).split(128):
                loss = nn.functional.mse_loss(model(inputs[batch]).flatten(), labels[batch])
                optimizer.zero_grad()
                loss.backward()
                optimizer.step()
            model.eval()
            with torch.no_grad():
                train_loss = nn.functional.mse_loss(model(inputs).flatten(), labels).item()
                val_loss = np.mean([np.mean((model(torch.from_numpy(r[3])).flatten().numpy() - r[4]) ** 2)
                                    for r in validation_rows])
            print(f"{epoch},{train_loss:.8f},{val_loss:.8f}", file=log)
            if val_loss < best_loss:
                best_loss, best_epoch = val_loss, epoch
                torch.save(model.state_dict(), output_dir / "weights.pt")
    model.load_state_dict(torch.load(output_dir / "weights.pt", weights_only=True))
    model.eval()
    with torch.no_grad():
        evaluations = {}
        groups = {"all": test_rows, "opening": [r for r in test_rows if r[2] == 0]}
        if opening_benchmark:
            groups["fresh_opening"] = [r for r in test_rows if r[2] == 0 and r[0] in opening_benchmark]
        if synthetic_opening_test:
            groups["synthetic_opening_test"] = [r for r in test_rows if r[2] == 0 and r[0] in synthetic_opening_test]
        for name, group in groups.items():
            evaluations[name] = {
                "mlp": evaluate(group, lambda x, _: model(torch.from_numpy(x)).flatten().numpy(),
                                (.03, .05, .08, .10, .15)),
                "immediate_points": evaluate(group, lambda _, points: points),
            }
    metrics = {"best_epoch": best_epoch, "split_counts": [len(train), len(validation_rows), len(test_rows)],
               "validation_seeds": sorted(validation), "test_seeds": sorted(test),
               "opening_benchmark_seeds": sorted(opening_benchmark),
               "synthetic_opening_test_seeds": sorted(synthetic_opening_test), "width": width, "layers": layers,
               "evaluations": evaluations}
    (output_dir / "metrics.json").write_text(json.dumps(metrics, indent=2) + "\n")
    print(f"Finished width {width}, best epoch {best_epoch}", flush=True)


if __name__ == "__main__":
    main()
