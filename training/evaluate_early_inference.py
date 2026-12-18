"""Evaluate an early whole-hand ranker with exact normalization on held-out games."""

import argparse
import json
from pathlib import Path

import numpy as np
import torch

from train_hand_inference import Dataset, Ranker, evaluate, load


def paired_gain(delta, seeds):
    games, group = np.unique(seeds, return_inverse=True)
    sums = np.bincount(group, weights=delta)
    counts = np.bincount(group)
    draws = np.random.default_rng(31).integers(len(games), size=(5000, len(games)))
    means = sums[draws].sum(axis=1) / counts[draws].sum(axis=1)
    return {"gain_nats": float(np.mean(delta)),
            "95% game bootstrap": np.quantile(means, [.025, .975]).tolist()}


@torch.no_grad()
def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("games", type=Path)
    parser.add_argument("sampled_candidates", type=Path)
    parser.add_argument("exact_candidates", type=Path)
    parser.add_argument("models", type=Path)
    parser.add_argument("--bayes-dir", type=Path)
    parser.add_argument("--bayes-candidates", type=Path)
    args = parser.parse_args()
    torch.set_num_threads(4)
    report = json.loads((args.models / "metrics.json").read_text())
    test = set(report["split_game_seeds"]["test"])
    samples = {(row[0], row[7]): row for row in load(args.games, args.sampled_candidates, early=True)[0]
               if row[0] in test}
    example = next(iter(samples.values()))
    models = {}
    for name in ("position_only", "history"):
        model = Ranker(len(example[1]), example[2].shape[1], name == "history", 28)
        model.load_state_dict(torch.load(args.models / f"{name}.pt", weights_only=True))
        models[name] = model.eval()

    bayes = {}
    if args.bayes_dir:
        for file in args.bayes_dir.glob("*.txt"):
            for line in file.read_text().splitlines():
                seed, index, count, persistent, sampled, moves, downweighted, timeout = line.split()
                bayes[int(seed), int(index)] = (int(count), float(persistent), float(sampled),
                                                int(moves), int(downweighted), int(timeout))
        if set(bayes) != set(samples):
            raise ValueError("Bayes results do not match the held-out sampled positions")
        if args.bayes_candidates:
            samples = {(row[0], row[7]): row for row in
                       load(args.games, args.bayes_candidates, early=True, sample_limit=64)[0]
                       if row[0] in test}
            if set(bayes) != set(samples):
                raise ValueError("Bayes results do not match the 64-hand pools")
        data = Dataset(list(samples.values()), raw_hands=True)
        indexes = np.arange(len(samples))
        losses = {"uniform": np.log(data.count),
                  **{name: evaluate(model, data, indexes) for name, model in models.items()},
                  "current_bayes": np.array([bayes[key][2] for key in samples])}
        sampled_metrics = {}
        for name, stage in (("all", None), ("opponent first play", 1), ("opponent second play", 2)):
            keep = data.stage == stage if stage is not None else np.ones(len(samples), dtype=bool)
            selected = [bayes[key] for key, included in zip(samples, keep) if included]
            sampled_metrics[name] = {
                "positions": int(keep.sum()),
                **{key: float(values[keep].mean()) for key, values in losses.items()},
                "history_gain_over_uniform": paired_gain(
                    (losses["uniform"] - losses["history"])[keep], data.seeds[keep]),
                "history_gain_over_bayes": paired_gain(
                    (losses["current_bayes"] - losses["history"])[keep], data.seeds[keep]),
                "backlog_reweighted_positions": sum(row[4] > 0 for row in selected),
                "backlog_timeouts": sum(row[5] for row in selected),
            }
        (args.models / "bayes-sampled-metrics.json").write_text(json.dumps(sampled_metrics, indent=2) + "\n")
        print(json.dumps(sampled_metrics, indent=2))
    results = []
    with args.exact_candidates.open() as stream:
        for line in stream:
            seed, index, count, actual, *masks = map(int, line.split())
            if seed not in test or count < 2:
                continue
            if len(masks) != count or masks.count(actual) != 1:
                raise ValueError(f"Invalid exact candidate set for {seed}/{index}")
            _, context, history, _, _, _, stage, _ = samples[seed, index]
            context = torch.from_numpy(context).unsqueeze(0)
            history = torch.from_numpy(history).unsqueeze(0)
            lengths = torch.tensor([history.shape[1]])
            bits = ((np.array(masks)[:, None] >> np.arange(28)) & 1).astype(np.float32)
            hands = torch.from_numpy(bits).unsqueeze(0)
            row = {"seed": seed, "stage": stage, "uniform": float(np.log(count))}
            for name, model in models.items():
                encoded = model.encode(context, history, lengths)
                scores = torch.cat([model.score_hands(encoded, chunk)[0] for chunk in hands.split(4096, dim=1)])
                row[name] = (scores.logsumexp(0) - scores[masks.index(actual)]).item()
            if bayes:
                recorded_count, loss, *_ = bayes[seed, index]
                if recorded_count != count:
                    raise ValueError(f"Bayes and exact candidate counts disagree for {seed}/{index}")
                row["bayes_persistent"] = loss
            results.append(row)
    if not results:
        raise ValueError("No held-out exact candidate sets")
    summary = {}
    for name, stage in (("all", None), ("opponent first play", 1), ("opponent second play", 2)):
        rows = [row for row in results if stage is None or row["stage"] == stage]
        if rows:
            summary[name] = {"positions": len(rows), "games": len({row["seed"] for row in rows}),
                             **{key: float(np.mean([row[key] for row in rows]))
                                for key in ("uniform", *models, *(("bayes_persistent",) if bayes else ()))}}
            if bayes:
                summary[name]["history_gain_over_bayes"] = paired_gain(
                    np.array([row["bayes_persistent"] - row["history"] for row in rows]),
                    np.array([row["seed"] for row in rows]))
    filename = "bayes-exact-metrics.json" if bayes else "exact-metrics.json"
    (args.models / filename).write_text(json.dumps(summary, indent=2) + "\n")
    print(json.dumps(summary, indent=2))


if __name__ == "__main__":
    main()
