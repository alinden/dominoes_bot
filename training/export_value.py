"""Export a CPU value model as input-major dense layers for the C++ labeler."""
import argparse

import torch


def shifted_score_bias(weight, bias):
    """Cancel the 100-point increase in both score features."""
    return bias - (100 / 150) * (weight[:, 116] + weight[:, 117])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("checkpoint")
    coordinates = parser.add_mutually_exclusive_group()
    coordinates.add_argument("--shift-scores-to-250", action="store_true",
                        help="export existing 150-point weights for score inputs shifted by 100")
    coordinates.add_argument("--scores-250", action="store_true",
                             help="export a model trained with --scores-250")
    args = parser.parse_args()
    state = torch.load(args.checkpoint, map_location="cpu", weights_only=True)
    keys = [key.removesuffix(".weight") for key in state if key.endswith(".weight")]
    if args.shift_scores_to_250 or args.scores_250:
        if state[f"{keys[0]}.weight"].shape[1] != 120:
            parser.error("250-point score encodings require the engine's 120-feature input")
        print("score250-raw" if args.scores_250 else "score250")
    print(len(keys))
    for index, key in enumerate(keys):
        weight, bias = state[f"{key}.weight"], state[f"{key}.bias"]
        if args.shift_scores_to_250 and index == 0:
            bias = shifted_score_bias(weight, bias)
        print(weight.shape[1], weight.shape[0])
        print(*bias.tolist())
        print(*weight.T.flatten().tolist())


if __name__ == "__main__":
    main()
