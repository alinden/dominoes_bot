# Round-settlement labels

This pilot uses the completed Bayes versus Baseline series. The replay converter
takes the scoreboard and the two decision logs. It reproduces each seeded deal
and marks logged choices with at least two scored moves and at most 200 feasible
opponent hands.

From the repository root, with a Release C++ build configured:

```sh
match=target/bot-match-logs/bayes-settlement-20pairs
python3 training/replay_match.py "$match/scoreboard.log" "$match"/cpp-depth-*/*.log \
  > target/neural-replay.txt
cmake --build cpp/build/release --parallel 4
g++ -std=c++20 -O3 -Icpp/include training/label_positions.cpp \
  cpp/build/release/libdominoes_greedy.a cpp/build/release/libdominoes_search.a \
  cpp/build/release/libdominoes_engine.a \
  -pthread -o target/label_positions
target/label_positions 50 200 8 < target/neural-replay.txt \
  > target/neural-pilot.jsonl 2> target/neural-pilot.log
```

The labeler takes the number of positions, maximum worlds per position, and
seconds per position. Pass `all` in place of the number to attempt every
eligible position. It cycles through deal seeds, prioritizing positions with
five or fewer remaining draws and close depth-15 scores. It allocates distinct
draw orders across the feasible hands and enumerates those orders when they fit
within each hand's share of the budget. The search uses a conservative bound
of at most 68 actions. A position contributes only when all selected hands
and all distinct root moves finish within the deadline. The progress log records
skipped positions and runtime.

An optional fourth argument supplies a previous run's progress log. The labeler
then attempts only positions that timed out in that run. To give the difficult
positions more time while keeping the completed labels:

```sh
target/label_positions all 200 8 < target/neural-replay.txt \
  > target/neural-full.jsonl 2> target/neural-full.log
target/label_positions all 200 30 target/neural-full.log < target/neural-replay.txt \
  > target/neural-retry.jsonl 2> target/neural-retry.log
cat target/neural-full.jsonl target/neural-retry.jsonl > target/neural-full-retried.jsonl
```

Each JSONL row contains a move's target conditional on a particular opponent
hand. Its value averages the evaluated draw orders for that hand. The row carries
the pre-move and post-move state, the scoring player's seat, and whether the move
itself ended the round. The boneyard size is included for learning. The draw
order stays out of the features. Keep rows with the same deal seed together
when splitting training and validation, including the seat-swapped game.

## Generate fresh boards

```sh
target/label_positions generate 5000 24 2 100000 \
  > target/neural-5000.jsonl 2> target/neural-5000.log
```

The arguments select the number of boards, maximum draw orders per hand,
seconds per board, and first deal seed. Fresh games use greedy
play, occasional random moves, and a policy that sheds high-pip tiles.
The generator keeps at most eight positions per seed and deduplicates
by spinner and ordered board chains, independent of both hands and scores.

The quotas are 10% positions with an empty boneyard from rounds that ended in
a lock, 20% positions with one or two tiles in the mover's hand, 25% positions
with both jamming and non-jamming moves against the dealt opponent hand, and
45% other positions. The rollout identifies candidate positions. The same
round-settlement search as the replay labeler supplies their labels.

This batch focuses on boards with at least 13 placed tiles and at most six
tiles in the boneyard. It scores every distinct legal move conditional on the
dealt opponent hand, using every draw order through four remaining tiles and
sampling up to 24 distinct orders otherwise. The data stores the scenario
hands and boneyard size. It excludes the hidden draw order.

The optional final argument selects the maximum number of hands per board.
The generator keeps the dealt hand and samples additional distinct hands
consistent with the recorded plays, draws, and passes. An empty boneyard
leaves just one possible hand. All selected hands must finish before the
board is saved.

```sh
target/label_positions generate 50000 24 8 300000 10 \
  > target/neural-50000-10hands.jsonl 2> target/neural-50000-10hands.log
```

## Train the pilot evaluator

With CPU PyTorch installed in the training virtual environment, run:

```sh
target/neural-venv/bin/python training/train_value.py \
  target/neural-pilot.jsonl target/neural-models
```

The encoder uses the post-move state from the scoring player's perspective.
Its 120 inputs record both hands, played tiles, exposed pips and doubles by
direction, both scores, the next player, and the boneyard size. Every training
example follows a tile play, so the previous-pass flag is always clear.

The script trains a linear scorer and a one-hidden-layer network with 32 units.
It compares both against the engine's score heuristic on whole held-out deal
seeds. Moves that immediately settle a round use the engine's value directly
and are excluded from training and prediction-error metrics.

`metrics.json` contains the held-out scores. Best move rate measures how often
the top-ranked move has the highest label. Mean regret measures how much value
the top-ranked move gives up relative to the best label. Both ranking metrics
average by decision, giving equal weight to positions with many or few
informative opponent hands. A hand is informative if at least two moves have
different target values. The `.pt` files contain the learned weights.

Run the architecture sweep on a fixed dataset:

```sh
target/neural-venv/bin/python training/train_value.py --sweep \
  target/neural-full.jsonl target/neural-size-sweep
```

The sweep trains one through four hidden layers at each of two widths, 32 and
128 units per layer. All runs use the same features, deal split, optimizer,
minibatch order, and number of epochs. The report adds training loss, parameter
count, and elapsed training time for each model. The best model on these held-out
deals still needs a check on fresh seeds before using it in the engine.
To train only selected networks, put `--architectures 2x128 3x128` after the
dataset and output paths.

Pass `--score-feature` to add the engine's current score heuristic as a 121st
input. Compare a run with this flag against a run without it using the same
dataset. The heuristic also remains a standalone benchmark in both reports.

The report includes `training_rank` for the same move-ranking metrics on the
training boards. Use `--reference LABELS REPORT` to also evaluate the held-out
seeds listed in an earlier report. The reference seeds must be disjoint from
the current dataset. This keeps a comparison fixed when the new dataset changes
how many hands each board contributes.

## Benchmark move ordering

Export the linear, 1×32, and 2×128 checkpoints from the 50,000-board run:

```sh
for model in linear 1x32 2x128; do
  target/neural-venv/bin/python training/export_value.py \
    "target/neural-50000-models/${model}.pt" > "target/neural-50000-models/${model}.weights"
done
target/label_positions benchmark 20 24 2 \
  target/neural-50000-models/{linear,1x32,2x128}.weights \
  < target/neural-replay.txt > target/neural-order-benchmark.csv
```

The benchmark takes the number of positions per boneyard-size group, draw
orders per dealt hand, and a deadline in seconds. It compares the previous
search, bounded pruning with the original move order, and bounded pruning
with the score heuristic and each model. The CSV includes elapsed time, searched
nodes, and draw cutoffs. Settled values must agree across completed runs.

Each root move is still scored independently to obtain an exact value for the
sampled scenarios. Inside its subtree, alpha-beta bounds both players' choices,
and the unevaluated probability mass bounds the possible contribution of
remaining draw outcomes. The orderer ranks moves. The search bounds determine
the cutoffs.

To compare 1×32 at every eligible node with 1×32 only when at least seven
boneyard tiles remain, include the full set of logged decisions and run:

```sh
match=target/bot-match-logs/bayes-settlement-20pairs
python3 training/replay_match.py "$match/scoreboard.log" "$match"/cpp-depth-*/*.log \
  --max-hands 200000 > target/neural-order-replay-all.txt
target/label_positions benchmark-early 6 24 8 \
  target/neural-50000-models/{linear,1x32,2x128}.weights \
  < target/neural-order-replay-all.txt > target/neural-pruning-moves-3-4.csv
```

This selects up to six decisions each before the third and fourth tile
placements. Pruning with the original move order is the control.
Use `benchmark-early-wide` with the same arguments to compare the 1×32 and
2×128 hybrids on the identical positions and draw samples.
Append `5 8` to compare the fifth and sixth placements with a minimum
boneyard size of eight for learned ordering.
Use `benchmark-early-medium` and add the 2×64 weights after the other model
paths to include the medium model in either matched timing test.

## Label earlier boards

`benchmark-band` generates fresh decisions with six through twelve tiles
already placed. It compares the original move order with the 1×32, 2×64,
and 2×128 models. Each model orders moves while at least eight tiles remain
in the boneyard. The comparison uses the same hands and draw samples for
every policy, with four search workers as in production labeling.

```sh
target/label_positions benchmark-band 28 12 5 400000 5 \
  target/neural-50000-models/1x32.weights \
  target/neural-50000-medium/2x64.weights \
  target/neural-50000-models/2x128.weights \
  > target/neural-band-pilot.csv 2> target/neural-band-pilot.log
```

The numeric arguments are board count, draw orders per hand, seconds per
board per policy, first seed, and maximum hands per board. Use
`generate-band` with the same arguments followed by two policy names,
one for boards with six through eight tiles placed and one for nine through
twelve. Policy names are `original`, `1x32`, `2x64`, and `2x128`. The
generator targets equal numbers at each board size and saves only boards
where every selected hand and root move reached settlement.
Append a first and last board size to `benchmark-band` to time a different
range. Append a single policy name after the range to measure just that
policy. For example, `3 5 2x128` tests boards with three through five tiles
already placed using the 2×128 hybrid.

To train on the early band while retaining late positions:

```sh
target/neural-venv/bin/python -u training/train_value.py \
  target/neural-10000-early.jsonl target/neural-early-mixed-models \
  --architectures 2x64 2x128 --skip-linear \
  --mix-late target/neural-50000-10hands.jsonl target/neural-50000-models/metrics.json
```

The trainer reserves every fifth early deal seed and reuses the 50,000-board
run's late holdout. It samples one late training board for every three early
training boards and gives each board equal total weight in the loss. Metrics
include training and held-out move ranking separately for both stages.
Pass `--late-share .5` for an even board mix. To compare the two wider models
on that mix, use `--architectures 2x128 2x256` in the same command.

To compare the 6–12 specialist with the policy that labeled the original
early dataset, run:

```sh
target/neural-venv/bin/python training/export_value.py \
  target/neural-early-specialist/2x128.pt > target/neural-early-specialist/2x128.weights
target/label_positions benchmark-phases 70 12 8 700000 5 \
  target/neural-early-specialist/2x128.weights target/neural-50000-medium/2x64.weights \
  target/neural-50000-models/2x128.weights \
  > target/neural-6-12-phases.csv 2> target/neural-6-12-phases.log
```

The specialist orders moves on nodes with 6–12 tiles placed and at least
eight boneyard tiles. The late-model variants switch to the old 2×64 from
13 tiles placed, with separate runs for 4–6 and 8+ boneyard tiles.
Unmatched nodes use the original move order.

Use `benchmark-queue` with the same arguments to compare one hand at a time
with a shared four-worker queue. Both runs use the specialist plus late
4–6 ordering policy and check that the per-hand scores match.

Generate an additional batch with the shared queue, excluding every layout
already in the first early dataset:

```sh
python3 training/board_keys.py target/neural-10000-early.jsonl \
  > target/neural-10000-early-board-keys.txt
target/label_positions generate-phases 10000 12 8 800000 5 \
  target/neural-early-specialist/2x128.weights target/neural-50000-medium/2x64.weights \
  target/neural-50000-models/2x128.weights target/neural-10000-early-board-keys.txt \
  > target/neural-10000-early-extra.jsonl 2> target/neural-10000-early-extra.log
```

The queue shares workers across hands. It saves each hand's values separately
and retains a board only once all selected hands reach settlement.

To retrain the specialist after verifying the two early batches are disjoint:

```sh
cat target/neural-10000-early.jsonl target/neural-10000-early-extra.jsonl \
  > target/neural-20000-early.jsonl
target/neural-venv/bin/python -u training/train_value.py \
  target/neural-20000-early.jsonl target/neural-early-specialist-20000 \
  --architectures 2x128 2x64 --skip-linear --balance-boards \
  --holdout-report target/neural-early-specialist/metrics.json
```

The original early holdout stays fixed, and all additional boards are
available for training. The report uses the same ranking and regret metrics
as the first specialist run.

The trainer also accepts `--architectures 2x64`. Use `--skip-linear` when the
linear baseline is already available for the same dataset and feature setup.

## Record and replay Fast self-play

Build the native trajectory tool and record games to a new directory:

```sh
cmake -S cpp -B cpp/build/release -DCMAKE_BUILD_TYPE=Release
cmake --build cpp/build/release --target dominoes_self_play --parallel
cpp/build/release/dominoes_self_play record web/public/engine/immediate target/fast-self-play-pilot 20 2740000 4
cpp/build/release/dominoes_self_play replay target/fast-self-play-pilot
```

The required numeric arguments to `record` are game count, first seed, and
concurrent games. Optional arguments set the non-opening move-search budget in seconds
(default 2) and the ending rule (`immediate` or `finish-round`). Both seats use the native Fast preset with one
search worker each, including the 10-second opening search and standard
inference. The recorder prints a per-game timing CSV to standard output.
The recorder starts each game at 0–0 and plays to 250 under Standard rules by default.
For Finish Round, pass `2 finish-round` and use `web/public/engine` as the model directory. Capture the engine
revision and the four model file hashes with any dataset intended for training.

Each completed seed has a text file. Its header gives the format version, seed,
target, ending rule, initial scores, and the non-opening search budget for new recordings. A `D` record gives all 28 tile IDs in deal
order, then a tab and the post-deal snapshot. An `A` record gives the action
(`move TILE DIRECTION`, `draw`, `pass`, or `highest-double`), then a tab, the
event fields, another tab, and the post-action snapshot. Directions are left,
right, up, down (0–3). Event fields give actor, drawn tile, play points, actual
placement tile and direction, round-end reason (dominoes or locked, 0–1), bonus
recipient, and bonus points. Missing event fields use -1 for IDs and 0 for points.

A snapshot gives phase (awaiting deal, awaiting highest double, playing, match
complete, 0–3), active seat, winner, each seat's score and count-prefixed hand,
the count-prefixed boneyard, board score, board shape (empty, snake, spinner
only, tee, cross, 0–4), spinner ID, and the four count-prefixed chains as tile ID
and exposed-pip pairs. Seats are 0 and 1. Missing seats or spinner use -1.

These are private training records. When making an observation for one seat,
expose its own tiles and the public actions. Use the other seat's hand for
labels and keep its unrevealed draws and the boneyard order out of the features.
Replay uses the logged deals and actions, compares all event and snapshot fields,
and checks both seats' hard constraints on live positions.

### Train a whole-hand inference pilot

Export candidate sets from verified trajectories, then train the current-position
and history models with the same game-level splits:

```sh
cpp/build/release/dominoes_self_play replay target/fast-self-play-300-run/games target/fast-self-play-300-run/candidates.tsv
target/neural-venv/bin/python training/train_hand_inference.py target/fast-self-play-300-run/games target/fast-self-play-300-run/candidates.tsv target/fast-self-play-300-run/inference
```

The candidate file records the seed, trajectory record number, legal candidate
count, and actual opponent hand mask at each live turn handoff. Rows with
2–200 candidates also include every legal hand mask. The trainer scores complete
hands and normalizes over that candidate set. Its history features skip the
identity of private opponent draws. Check `metrics.json` for coverage, held-out
game seeds, selected validation epochs, and test log loss against uniform.

For early-round inference, append `--early` to the replay command after the
candidate filename and to the training command. This selects the opponent's
first two placements and excludes forced highest-double openings as targets.
Each example includes the actual hand and up to 255 uniformly sampled distinct
legal alternatives. The early model uses the raw candidate tile mask.

For exact evaluation, replay only held-out game files with `--early-exact`
in place of `--early`. This exports all legal candidates for a deterministic
subset of early turns. Pass the full games directory, sampled candidate file,
exact candidate file, and trained model directory to
`training/evaluate_early_inference.py`.

The `dominoes_self_play bayes MODEL_DIR GAME_FILE SAMPLED_CANDIDATES` command
replays Fast's inference on one held-out game and prints one whitespace-separated
row per requested position. Fields are game seed, record number, feasible hand
count, persistent whole-hand log loss, sampled log loss after backlog weighting,
backlog moves checked, candidates downweighted, and whether the backlog timed
out. Write each game's output to a separate text file in one directory, then
pass that directory as `--bayes-dir` to the early evaluator. To match Fast’s
64-hand breadth, retain the first 64 masks of each sampled row (the true hand
and up to 63 randomly ordered alternatives) and pass that candidate file as
`--bayes-candidates` to the evaluator. The sampled comparison uses the same
pool for every model with the existing two-second Bayes backlog budget. Exact normalization compares persistent weights because
Fast only applies backlog weights to sampled hands.

Run `training/early_inference_learning_curve.py RUN_DIR PILOT_GAMES PILOT_CANDIDATES`
to compare nested training sets, an additional trial with the pilot games, and
a compact history model. Export the pilot candidates with `--early` first.
The script uses the original validation and test games and the shared 64-hand
Bayes pools. Results and checkpoints go under `RUN_DIR/early-learning-curve`.

The learning-curve script accepts `--compact-only` to add missing compact-model
trials to the existing report. For a midgame comparison, export with
`dominoes_self_play replay OUTPUT_DIR midgame-candidates.tsv --midgame`. Keep the
first four fields and up to 64 hand masks per line in `midgame-candidates-64.tsv`,
then run the learning-curve script with `--midgame`. This trains on live handoffs
with 6–12 tiles on the board, using the original game splits.

Use `--third-fourth` in the replay candidate exporter to select live handoffs
immediately after the opponent's third or fourth tile placement in the round.
Draws and passes do not advance the placement count. Candidate sampling uses
the same format as `--early`.

### Play-test learned inference

Use `export_hand_inference.py` with the 32-unit opening checkpoint and the
third/fourth-play checkpoint to export native weights and verification fixtures.
Build `dominoes_inference_match`, then run `verify WEIGHTS FIXTURE` for each
model. The check compares live replay features and logits against PyTorch.

```sh
cpp/build/release/dominoes_inference_match web/public/engine/immediate early.weights later.weights 100 4 2752000
```

Arguments after the weights are paired deals, concurrent pairs, and first deal
seed. Each deal is played twice, swapping the learned and Bayes seats. Both
seats use standard Fast move-search budgets. Learned inference replaces
sampled Bayes weights on eligible decisions immediately after the opponent's
first or second placement, and after their third or fourth placement when
they have not drawn. The persistent Bayes state remains available for fallback
turns. The CSV includes the winner, final scores, and learned turns by phase.

### Record on another machine

On a machine with Bash, CMake, and a C++20 toolchain, run the portable script
from a checkout with the Standard model files or from the matching source
bundle:

```sh
bash training/run_self_play.sh 500 2760000 4 ../self-play-2760000
```

Choose a new output directory and a seed range that does not overlap another
collection. The script builds a Release recorder, runs standard Fast self-play,
verifies the trajectories, and writes a `results.tar.gz` archive in the output
directory. Copy that archive back to the training machine. `timing.csv` gains
one row per completed game.

The native exporter and verifier also support a 64-unit GRU with the same
64-unit hand scorer. To test one all-placement checkpoint, pass its weight path
in both model slots and use
`PAIRS WORKERS SEED_FILE --all-placements TIMING_CSV` for the trailing arguments.
This mode scores the full legal hand range and samples for normal Fast search.
It applies the same choice test as the `--choice-placements` replay export.
