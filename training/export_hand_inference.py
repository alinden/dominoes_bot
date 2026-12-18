"""Export a 32- or 64-unit hand ranker and a replay fixture for the native play test."""

import argparse
from pathlib import Path

import numpy as np
import torch

from train_hand_inference import Ranker, load

KEYS = (
    "gru.weight_ih_l0", "gru.weight_hh_l0", "gru.bias_ih_l0", "gru.bias_hh_l0",
    "context.0.weight", "context.0.bias", "hand.weight",
    "scorer.1.weight", "scorer.1.bias", "scorer.3.weight", "scorer.3.bias",
)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("checkpoint", type=Path)
    parser.add_argument("games", type=Path)
    parser.add_argument("candidates", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    torch.set_num_threads(2)
    weights = torch.load(args.checkpoint, weights_only=True)
    samples, _ = load(args.games, args.candidates, early=True, sample_limit=64)
    seed, context, history, hands, _, _, _, record = next(
        row for row in samples if len(row[3]) == 64 and ((row[2][:, -38] == 1) &
                                                        (row[2][:, -2] == 0)).any()
    )
    width = weights["gru.weight_hh_l0"].shape[1]
    if width not in (32, 64):
        raise ValueError(f"Unsupported native GRU width {width}")
    model = Ranker(len(context), history.shape[1], True, 28, history_units=width)
    model.load_state_dict(weights)
    model.eval()
    with args.output.with_suffix(".weights").open("w") as stream:
        stream.write(f"hand-ranker-gru{width}-v1\n")
        for key in KEYS:
            tensor = weights[key].numpy().ravel()
            stream.write(f"{key} {len(tensor)}\n")
            np.savetxt(stream, tensor[None], fmt="%.9g")
    tiles = ((np.array(hands)[:, None] >> np.arange(28)) & 1).astype(np.float32)
    with torch.no_grad():
        encoded = model.encode(torch.from_numpy(context)[None], torch.from_numpy(history)[None],
                               torch.tensor([len(history)]))
        scores = model.score_hands(encoded, torch.from_numpy(tiles)[None])[0].numpy()
    with args.output.with_suffix(".fixture").open("w") as stream:
        stream.write(f"{(args.games / f'{seed}.txt').resolve()}\n{record} {len(history)} {len(hands)}\n")
        np.savetxt(stream, context[None], fmt="%.9g")
        np.savetxt(stream, history, fmt="%.9g")
        for hand, score in zip(hands, scores):
            stream.write(f"{hand} {score:.9g}\n")


if __name__ == "__main__":
    main()
