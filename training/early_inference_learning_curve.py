"""Compare nested training sets and one compact early whole-hand ranker."""

import argparse
import json
from pathlib import Path

import numpy as np
import torch

from evaluate_early_inference import paired_gain
from train_hand_inference import Dataset, evaluate, load, train


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("run", type=Path)
    parser.add_argument("pilot", type=Path)
    parser.add_argument("pilot_candidates", type=Path)
    parser.add_argument("--compact-only", action="store_true")
    parser.add_argument("--midgame", action="store_true")
    parser.add_argument("--additional", nargs=2, type=Path, metavar=("GAMES", "CANDIDATES"))
    parser.add_argument("--one-second", nargs=2, type=Path, metavar=("GAMES", "CANDIDATES"))
    args = parser.parse_args()
    torch.set_num_threads(4)
    run = args.run
    source = run / "early-inference"
    phase = "midgame" if args.midgame else "early"
    output = run / ("midgame-inference" if args.midgame else "early-learning-curve")
    if args.additional:
        output = args.additional[0].resolve().parent / "learning-curve"
    output.mkdir(exist_ok=True)
    split = json.loads((source / "metrics.json").read_text())["split_game_seeds"]
    samples, coverage = load(run / "games", run / f"{phase}-candidates.tsv", early=True)
    pilot = [] if args.midgame else load(args.pilot, args.pilot_candidates, early=True)[0]
    pilot_seeds = sorted({row[0] for row in pilot})
    if set(pilot_seeds).intersection(sum(split.values(), [])):
        raise ValueError("Pilot seeds overlap the original splits")
    additional = load(*args.additional, early=True)[0] if args.additional else []
    mixed = load(*args.one_second, early=True)[0] if args.one_second else []
    additional_seeds = sorted({row[0] for row in additional})
    mixed_seeds = sorted({row[0] for row in mixed})
    all_seeds = sum(split.values(), []) + pilot_seeds + additional_seeds + mixed_seeds
    if len(all_seeds) != len(set(all_seeds)):
        raise ValueError("Game cohorts overlap")
    data = Dataset(samples + pilot + additional + mixed, raw_hands=True)
    validation = np.flatnonzero(np.isin(data.seeds, split["validation"]))
    test_samples, _ = load(run / "games", run / f"{phase}-candidates-64.tsv", early=True, sample_limit=64)
    test_seeds = set(split["test"])
    test_samples = [row for row in test_samples if row[0] in test_seeds]
    test = Dataset(test_samples, raw_hands=True)
    test_idx = np.arange(len(test_samples))
    bayes = {}
    for file in (run / f"{phase}-bayes-64").glob("*.txt"):
        for row in file.read_text().splitlines():
            seed, record, _, _, loss, *_ = row.split()
            bayes[int(seed), int(record)] = float(loss)
    bayes_loss = np.array([bayes[row[0], row[7]] for row in test_samples]) if bayes else None
    metrics_path = output / "metrics.json"
    report = json.loads(metrics_path.read_text()) if args.compact_only else {}
    experiments = [(f"gru32-{n}", split["train"][:n], {}) for n in (50, 100, 210)]
    experiments += [
        ("gru32-230", split["train"] + pilot_seeds, {}),
        ("gru16-210", split["train"], dict(history_units=16, scorer_units=32, scorer_layers=1)),
    ]
    if args.compact_only:
        compact = dict(history_units=16, scorer_units=32, scorer_layers=1)
        experiments = [(f"gru16-{n}", split["train"][:n], compact) for n in (50, 100, 210)]
        experiments.append(("gru16-230", split["train"] + pilot_seeds, compact))
        experiments = [trial for trial in experiments if trial[0] not in report]
    if args.additional:
        compact = dict(history_units=16, scorer_units=32, scorer_layers=1)
        base = split["train"] + pilot_seeds
        expanded = base + additional_seeds
        experiments = [(f"gru16-{len(expanded)}-standard", expanded, compact)]
        if mixed_seeds:
            experiments.append((f"gru16-{len(expanded + mixed_seeds)}-mixed",
                                expanded + mixed_seeds, compact))
    if args.midgame:
        experiments = [
            ("position-only", split["train"], dict(scorer_units=32, scorer_layers=1)),
            ("gru16-210", split["train"], dict(history_units=16, scorer_units=32, scorer_layers=1)),
        ]
        (output / "coverage.json").write_text(
            json.dumps({"/".join(key): n for key, n in sorted(coverage.items())}, indent=2) + "\n")
    for name, seeds, architecture in experiments:
        indexes = np.flatnonzero(np.isin(data.seeds, seeds))
        model, epoch = train(data, indexes, validation, name != "position-only", 18, output / f"{name}.pt", **architecture)
        loss = evaluate(model, test, test_idx)
        validation_loss = evaluate(model, data, validation).mean()
        results = {}
        groups = [("all", np.ones(len(test_samples), dtype=bool))]
        if args.midgame:
            tiles = test.context[:, 28:56].sum(dim=1).numpy()
            groups.extend((("6–8 tiles placed", tiles <= 8), ("9–12 tiles placed", tiles >= 9),
                           ("one opponent tile", test.size == 1), ("3+ opponent tiles", test.size >= 3)))
        else:
            groups.extend((("first play", test.stage == 1), ("second play", test.stage == 2)))
        for label, keep in groups:
            if not keep.any():
                continue
            results[label] = {
                "positions": int(keep.sum()), "model_loss": float(loss[keep].mean()),
                "uniform_loss": float(np.log(test.count[keep]).mean()),
                "gain_over_uniform": paired_gain(np.log(test.count[keep]) - loss[keep], test.seeds[keep]),
            }
            if bayes_loss is not None:
                results[label]["bayes_loss"] = float(bayes_loss[keep].mean())
                results[label]["gain_over_bayes"] = paired_gain(bayes_loss[keep] - loss[keep], test.seeds[keep])
        report[name] = {"training_games": len(seeds), "training_positions": len(indexes),
                        "epoch": epoch, "validation_loss": float(validation_loss), "test": results}
        print(name, json.dumps(report[name]), flush=True)
        metrics_path.write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
