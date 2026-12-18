"""Generate disjoint opening hands at empirically sampled free-opening scores."""
import argparse
from collections import Counter
import json
from pathlib import Path
import random


def free_openings(games):
    for path in sorted(games.glob("*.txt")):
        with path.open() as source:
            for line in source:
                if not line.startswith("D "):
                    continue
                state = list(map(int, line.split("\t")[-1].split()))
                if state[0] != 2:
                    continue
                seat = state[1]
                first = 3
                second = first + 2 + state[first + 1]
                own, opponent = (first, second) if seat == 0 else (second, first)
                hand = state[own + 2:own + 2 + state[own + 1]]
                yield state[own], state[opponent], sum(1 << tile for tile in hand)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("games", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--laptop", type=int, default=13000)
    parser.add_argument("--cloud", type=int, default=5500)
    args = parser.parse_args()
    observations = list(free_openings(args.games))
    if not observations or min(args.laptop, args.cloud) < 1:
        parser.error("Need observed free openings and positive batch sizes")
    blocked = set(observations)
    scores = [(own, other) for own, other, _ in observations]
    rng = random.Random(912347)
    args.output.mkdir(parents=True, exist_ok=True)
    summary = {"observed_free_openings": len(observations),
               "observed_score_pairs": len(set(scores)), "generator_seed": 912347}
    for name, count, first_id in (("laptop", args.laptop, 3100000), ("cloud", args.cloud, 3200000)):
        histogram = Counter()
        with (args.output / f"{name}.txt").open("x") as output:
            for key in range(first_id, first_id + count):
                own, other = rng.choice(scores)
                while True:
                    mask = sum(1 << tile for tile in rng.sample(range(28), 7))
                    state = own, other, mask
                    if state not in blocked:
                        blocked.add(state)
                        break
                print(key, *state, file=output)
                histogram[own // 50, other // 50] += 1
        summary[name] = {"attempts": count, "score_bins_of_50": {str(k): v for k, v in sorted(histogram.items())}}
    (args.output / "generation.json").write_text(json.dumps(summary, indent=2) + "\n")


if __name__ == "__main__":
    main()
