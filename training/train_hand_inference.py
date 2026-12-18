"""Train a whole-hand ranker from self-play trajectories and replayed legal hands."""

import argparse
from collections import Counter
import json
from pathlib import Path
import random

import numpy as np
import torch
from torch import nn
from torch.nn import functional as F


TILES = [(high, low) for high in range(7) for low in range(high + 1)]
SUITS = np.array([[pip in tile for pip in range(7)] for tile in TILES], dtype=np.float32)
DOUBLES = np.array([high == low for high, low in TILES])
ACTIONS = {"move": 0, "highest-double": 1, "draw": 2, "pass": 3}


def snapshot(values, observer):
    active = values[1]
    offset = 3
    players = []
    for _ in range(2):
        score, size = values[offset:offset + 2]
        players.append((score, values[offset + 2:offset + 2 + size]))
        offset += 2 + size
    yard = values[offset]
    board_score, shape, spinner = values[offset + yard + 1:offset + yard + 4]
    offset += yard + 4
    placed = np.zeros(28, dtype=np.float32)
    if spinner >= 0:
        placed[spinner] = 1
    ends = np.zeros((4, 8), dtype=np.float32)
    lengths = []
    for direction in range(4):
        size = values[offset]
        offset += 1
        end = values[offset + 1] if size else 7
        ends[direction, end] = 1
        placed[values[offset:offset + 2 * size:2]] = 1
        lengths.append(size / 28)
        offset += 2 * size
    own_score, own_hand = players[observer]
    opponent_score, opponent_hand = players[1 - observer]
    own = np.zeros(28, dtype=np.float32)
    own[own_hand] = 1
    spinner_feature = np.eye(8, dtype=np.float32)[TILES[spinner][0] if spinner >= 0 else 7]
    return np.concatenate((own, placed, ends.ravel(), spinner_feature, lengths, [
        own_score / 250, opponent_score / 250, len(own_hand) / 14, len(opponent_hand) / 14,
        yard / 14, board_score / 30, shape / 4, float(active == observer),
    ])).astype(np.float32)


def action_feature(before, event, name, observer):
    actor, drawn, points, placement, direction = event[:5]
    tile = drawn if actor == observer and drawn >= 0 else placement
    action = np.zeros(4 + 29 + 5 + 2, dtype=np.float32)
    action[ACTIONS[name]] = 1
    action[4 + (tile if tile >= 0 else 28)] = 1
    action[33 + (direction if direction >= 0 else 4)] = 1
    action[-2:] = (float(actor == observer), points / 30)
    return np.concatenate((snapshot(before, observer), action))


def bucket(size, count):
    hand = "1" if size == 1 else "2" if size == 2 else "3–4" if size <= 4 else "5+"
    count_bin = ("1" if count == 1 else "2–10" if count <= 10 else
                 "11–50" if count <= 50 else "51–200" if count <= 200 else "201+")
    return hand, count_bin


def load(games, candidates_file, early=False, sample_limit=256):
    candidates = {}
    coverage = Counter()
    for line in candidates_file.read_text().splitlines():
        seed, index, count, actual, *hands = map(int, line.split())
        size = actual.bit_count()
        coverage[bucket(size, count)] += 1
        if count >= 2 and (early or count <= 200):
            expected = min(count, sample_limit) if early else count
            if len(hands) != expected or hands.count(actual) != 1:
                raise ValueError(f"Invalid candidates for {seed}/{index}")
            candidates[seed, index] = hands, hands.index(actual), size
    samples = []
    for path in sorted(games.glob("*.txt")):
        seed = int(path.stem)
        histories = [[], []]
        before = None
        placements = [0, 0]
        for index, line in enumerate(path.read_text().splitlines()[1:], 1):
            parts = line.split("\t")
            after = list(map(int, parts[-1].split()))
            if parts[0].startswith("D "):
                histories = [[], []]
                placements = [0, 0]
            elif after[0] == 2:
                name = parts[0].split()[1]
                event = list(map(int, parts[1].split()))
                if event[0] >= 0 and event[3] >= 0:
                    placements[event[0]] += 1
                for observer in range(2):
                    histories[observer].append(action_feature(before, event, name, observer))
                key = seed, index
                if key in candidates:
                    hands, target, size = candidates.pop(key)
                    observer = after[1]
                    samples.append((seed, snapshot(after, observer),
                                    np.stack(histories[observer]), hands, target, size,
                                    placements[1 - observer], index))
            before = after
    if candidates:
        raise ValueError("Some candidate rows did not match trajectory records")
    return samples, coverage


class Dataset:
    def __init__(self, samples, raw_hands=False):
        self.seeds = np.array([row[0] for row in samples])
        self.context = torch.tensor(np.stack([row[1] for row in samples]))
        self.length = torch.tensor([len(row[2]) for row in samples])
        self.history = torch.from_numpy(np.concatenate([row[2] for row in samples], axis=0))
        self.history_offset = self.length.cumsum(0) - self.length
        self.candidates = torch.full((len(samples), max(len(row[3]) for row in samples)), -1)
        self.target = torch.tensor([row[4] for row in samples])
        self.stage = np.array([row[6] for row in samples])
        self.size = np.array([row[5] for row in samples])
        self.count = np.array([len(row[3]) for row in samples])
        masks = sorted({mask for row in samples for mask in row[3]})
        ids = {mask: i for i, mask in enumerate(masks)}
        bits = ((np.asarray(masks)[:, None] >> np.arange(28)) & 1).astype(np.float32)
        self.features = torch.tensor(bits if raw_hands else np.concatenate(
            (bits, bits @ SUITS / 7, bits[:, DOUBLES]), axis=1))
        for i, row in enumerate(samples):
            self.candidates[i, :len(row[3])] = torch.tensor([ids[mask] for mask in row[3]])

    def batch(self, indexes):
        lengths = self.length[indexes]
        ids = self.candidates[indexes, :max(self.count[indexes])]
        steps = torch.arange(int(lengths.max()))
        valid_steps = steps < lengths[:, None]
        offsets = self.history_offset[indexes, None] + steps
        history = self.history[offsets.masked_fill(~valid_steps, 0)]
        history.masked_fill_(~valid_steps[:, :, None], 0)
        return (self.context[indexes], history, lengths, self.features[ids.clamp_min(0)],
                ids >= 0, self.target[indexes])


class Ranker(nn.Module):
    def __init__(self, context_size, event_size, use_history, hand_size=42,
                 history_units=32, scorer_units=64, scorer_layers=2):
        super().__init__()
        self.gru = nn.GRU(event_size, history_units, batch_first=True) if use_history else None
        self.context = nn.Sequential(nn.Linear(context_size + (history_units if use_history else 0), scorer_units), nn.ReLU())
        self.hand = nn.Linear(hand_size, scorer_units, bias=False)
        layers = [nn.ReLU()]
        for _ in range(scorer_layers - 1):
            layers.extend((nn.Linear(scorer_units, scorer_units), nn.ReLU()))
        self.scorer = nn.Sequential(*layers, nn.Linear(scorer_units, 1))

    def encode(self, context, history, lengths):
        if self.gru is not None:
            summaries, _ = self.gru(history)
            context = torch.cat((context, summaries[torch.arange(len(context)), lengths - 1]), dim=1)
        return self.context(context)

    def score_hands(self, context, hands):
        return self.scorer(context.unsqueeze(1) + self.hand(hands)).squeeze(-1)

    def forward(self, context, history, lengths, hands, valid):
        return self.score_hands(self.encode(context, history, lengths), hands).masked_fill(~valid, -torch.inf)


@torch.no_grad()
def evaluate(model, data, indexes):
    model.eval()
    losses = []
    for batch in np.array_split(indexes, max(1, (len(indexes) + 63) // 64)):
        *inputs, target = data.batch(batch)
        losses.extend(F.cross_entropy(model(*inputs), target, reduction="none").tolist())
    return np.asarray(losses)


def train(data, train_idx, val_idx, use_history, epochs, output, **architecture):
    torch.manual_seed(31)
    rng = np.random.default_rng(31)
    model = Ranker(data.context.shape[-1], data.history.shape[-1], use_history, data.features.shape[-1], **architecture)
    optimizer = torch.optim.AdamW(model.parameters(), lr=0.001)
    best = float("inf")
    for epoch in range(1, epochs + 1):
        model.train()
        total = 0.0
        for batch in np.array_split(rng.permutation(train_idx), (len(train_idx) + 63) // 64):
            *inputs, target = data.batch(batch)
            loss = F.cross_entropy(model(*inputs), target)
            optimizer.zero_grad()
            loss.backward()
            optimizer.step()
            total += loss.item() * len(batch)
        val = evaluate(model, data, val_idx).mean()
        print(f"{output.stem} epoch {epoch}: train {total / len(train_idx):.4f} val {val:.4f}", flush=True)
        if val < best:
            best = val
            best_epoch = epoch
            torch.save(model.state_dict(), output)
        elif epoch - best_epoch >= 5:
            break
    model.load_state_dict(torch.load(output, weights_only=True))
    return model, best_epoch


def summarize(data, idx, losses, early=False):
    rows = []
    groups = {"all": np.ones(len(idx), dtype=bool), "20–200 candidates, 3+ tiles":
              (data.count[idx] >= 20) & (data.size[idx] >= 3)}
    if early:
        groups = {"all": groups["all"], "opponent first play": data.stage[idx] == 1,
                  "opponent second play": data.stage[idx] == 2}
    buckets = [bucket(size, count) for size, count in zip(data.size[idx], data.count[idx])]
    for axis, label in enumerate(("hand size", "sampled candidate count" if early else "candidate count")):
        for value in sorted({item[axis] for item in buckets}):
            groups[f"{label} {value}"] = np.array([item[axis] == value for item in buckets])
    for group, mask in groups.items():
        if not mask.any():
            continue
        rows.append({"group": group, "positions": int(mask.sum()),
                     "games": int(len(set(data.seeds[idx][mask]))),
                     **{name: round(float(values[mask].mean()), 4) for name, values in losses.items()}})
    return rows


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("games", type=Path)
    parser.add_argument("candidates", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--epochs", type=int, default=18)
    parser.add_argument("--early", action="store_true", help="use sampled early-round candidate sets")
    args = parser.parse_args()
    torch.set_num_threads(4)
    args.output.mkdir(parents=True, exist_ok=True)
    samples, coverage = load(args.games, args.candidates, args.early)
    data = Dataset(samples, raw_hands=args.early)
    seeds = sorted(int(path.stem) for path in args.games.glob("*.txt"))
    random.Random(31).shuffle(seeds)
    train_end, val_end = int(len(seeds) * .7), int(len(seeds) * .85)
    splits = (seeds[:train_end], seeds[train_end:val_end], seeds[val_end:])
    train_idx, val_idx, test_idx = (np.flatnonzero(np.isin(data.seeds, split)) for split in splits)
    print(f"Eligible positions by split: {len(train_idx)}, {len(val_idx)}, {len(test_idx)}", flush=True)
    losses = {"uniform": np.log(data.count[test_idx])}
    epochs = {}
    for name in ("position_only", "history"):
        model, epochs[name] = train(data, train_idx, val_idx, name == "history",
                                    args.epochs, args.output / f"{name}.pt")
        losses[name] = evaluate(model, data, test_idx)
    report = {"coverage": {"/".join(key): n for key, n in sorted(coverage.items())},
              "split_game_seeds": dict(zip(("train", "validation", "test"), splits)),
              "best_epochs": epochs, "test": summarize(data, test_idx, losses, args.early)}
    (args.output / "metrics.json").write_text(json.dumps(report, indent=2) + "\n")
    print(json.dumps(report["test"], indent=2))


if __name__ == "__main__":
    main()
