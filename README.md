Beats you at dominoes.

**[bonefishdominoes.com](https://bonefishdominoes.com/)**

It plays two-player All Fives to 150 or 250 points. A game ends after round
scoring when one player reaches the target and leads. A tie starts another
round, even above the target. The browser runs the engine and its neural models on your device.

## How the AI works

### Infer the opponent's hand

Each player knows their own hand and the public history of the round. The AI
represents a possible opponent hand as a 28-bit tile mask and keeps a weight
for each feasible hand. Plays, draws, and passes rule out hands that conflict
with the rules. For example, a draw means the player had no playable tile
before they drew.

Bonefish's browser opponent and analysis modes use a 32-unit GRU
(gated recurrent unit) to encode the observed action history. A hand ranker
uses that encoding and the current position to score whole feasible hands.
The engine uses separate GRU weights for Standard and Finish Round and
samples search worlds from the resulting distribution. Review reconstructs
what the player knew at the selected turn, including their own draws and
only the public actions of their opponent.

The native terminal engine and historical comparison runs also support
search-based Bayesian inference. It tests observed moves against alternatives
under a candidate opponent hand and downweights hands when the played move
would have been substantially worse. Hard constraints apply before either
inference method.

### Search sampled futures

The engine uses a Monte Carlo approximation of expectiminimax. It samples
opponent hands from the current distribution and pairs them with possible
boneyard orders. Each legal move is scored against the same samples. Search
maximizes the bot's value on its turns, minimizes it on the opponent's turns,
and averages the outcomes at draws. When few hands or draw orders remain,
the C++ engine can enumerate them.

Search groups worlds that share a draw prefix and uses alpha-beta bounds to
skip branches that cannot change the choice. With a move deadline, it searches
at increasing depths and keeps the last complete pass. This lets it compare
all root moves at the same depth even if the next pass times out.

### Use neural models for ordering and evaluation

Three small networks specialize in opening, midgame, and endgame positions.
Their inputs include both hands in the sampled world, played tiles, exposed
ends, scores, and boneyard size. The models learn from positions scored by
search. Some opening labels use a midgame network at a cutoff, and deeper
labels come from search through round settlement under sampled hidden tiles.

During play, the networks order promising moves so search can find useful
bounds sooner. They also estimate the value of a position when search reaches
its depth limit. At round settlement, the browser looks up the estimated
probability of winning the game from the settled scores and the next opening
rule. Game review uses the same win-probability scale. The 250-point
variant uses provisional values from the 150-point table and networks,
projecting the scores into the range they were trained on. Its win-probability
table uses a local self-play correction around 100–50.

## Architecture

| Component | Responsibility |
| --- | --- |
| [C++ engine](cpp/src/game.cpp) and [board](cpp/src/board.cpp) | Headless All Fives rules, legal moves, spinner geometry, scoring, and round transitions. |
| [C++ search](cpp/src/search.cpp) and [hand inference](cpp/src/hand_candidates.cpp) | Sample hidden worlds, score moves, and update the opponent-hand distribution. Native search supports multiple workers. |
| [Neural search policy](cpp/include/dominoes/neural_search.hpp) | Shared model selection, move ordering, and depth-limit evaluation for the browser and native match bot. |
| [Browser](web/) | Vite and TypeScript render the interactive board. A Web Worker runs the C++ engine compiled to WebAssembly. GitHub Pages serves the static build. |
| [Training](training/) | C++ tools generate labels, PyTorch fits and evaluates models, and an exporter writes weights the C++ runtime can load. |
| [Tests and matches](cpp/tests/) | Rule and search fixtures include positions replayed from Scala. The [match runner](src/main/scala/bot_match.scala) can swap seats on the same deal seed and checks score agreement after each action. |

## Scala and C++

**Scala is the original implementation and the easiest place to read the core
algorithm.** Start with [the move-selection code](src/main/scala/robot.scala) and
the explicit [max](src/main/scala/max_node.scala),
[min](src/main/scala/min_node.scala), and [average](src/main/scala/avg_node.scala)
search nodes.

**C++ is the faster, current implementation behind the browser game.** It uses the
same underlying search ideas with compact hand representations, bounded
draw branches, shared search work across workers in native builds, and neural
move ordering and evaluation.

## Build, test, and experiment

### Play in the terminal

If you have a terminal release archive for your platform, extract it and
run `bin/bonefish-dominoes --fast` from the extracted directory. The archive bundles
the matching model weights and win-probability table for offline play.

To build from source, install CMake and a C++20 compiler. From the repo root:

```sh
cmake -S cpp -B cpp/build/release -DCMAKE_BUILD_TYPE=Release
cmake --build cpp/build/release --parallel
ctest --test-dir cpp/build/release --output-on-failure
mkdir -p web/public/engine/immediate
for asset in opening.weights specialist.weights late.weights win-probability.txt; do
  curl -fsSL "https://bonefishdominoes.com/engine/$asset" \
    -o "web/public/engine/$asset"
  curl -fsSL "https://bonefishdominoes.com/engine/immediate/$asset" \
    -o "web/public/engine/immediate/$asset"
done
./cpp/build/release/bonefish-dominoes --fast
```

`--fast` and `--full-strength` share the browser's neural
models, win-probability scoring, inference, and search presets. The
terminal shows moves as soon as search finishes. Use `--target 250` to
play to 250 points. Use `--model-dir DIR`
to select another model bundle, or `--workers N` to run native search
with more than one worker. Type `h` for controls.

The no-argument game uses greedy play without model files. `--search`,
`--depth N`, and `--bayes` select the original terminal search modes.
To record a trace, add `--log-decisions target/cpp-decisions.log`. The
log includes the real opponent hand for diagnostics.

### Install or package the terminal game

After building and downloading the model files, install to a user-owned prefix
or create a relocatable archive for the current build platform:

```sh
cmake --install cpp/build/release --prefix "$HOME/.local"
cpack --config cpp/build/release/CPackConfig.cmake -B target/terminal-release
```

The archive contains `bin/bonefish-dominoes` and its model bundle under
`share/dominoes`. To package a specific bundle instead of the browser
assets, configure CMake with `-DDOMINOES_MODEL_DIR=/path/to/models`.

### Play the Scala version

For Scala, install sbt and run:

```sh
sbt test
sbt -J-Xmx4G 'run --play_human --log-decisions target/decisions.log'
```

### Build and deploy the browser game

With Emscripten activated and Node.js installed, build the engine and fetch
the published weights and win-probability table. Local training is optional.

```sh
emcmake cmake -S cpp -B cpp/build/web -DCMAKE_BUILD_TYPE=Release
cmake --build cpp/build/web --parallel
mkdir -p web/public/engine
cp cpp/build/web/dominoes.mjs cpp/build/web/dominoes.wasm web/public/engine/
for asset in opening.weights specialist.weights late.weights win-probability.txt; do
  curl -fsSL "https://bonefishdominoes.com/engine/$asset" \
    -o "web/public/engine/$asset"
done
npm --prefix web ci
npm --prefix web run dev
```

The browser offers two opponents. Bonefish uses learned hand inference and
search. Under Standard rules, it samples up to 256 worlds and uses Jellyfish
networks to order root moves for exact pruning through 12 tiles placed.
Jellyfish ranks legal moves from public information and its own hand through
12 tiles placed, then switches to search. Jellyfish is available under
Standard rules. The opponent model weights ship with the website source.

Bonefish gets 10 seconds for a free opening. Under Standard rules, it gets four
seconds at one or two tiles placed, three seconds at three or four tiles
placed, and two seconds thereafter. Finish Round uses two seconds for
non-opening moves. The timer starts after inference and includes search time.
Jellyfish uses a one-second minimum for ordinary plays and a one-second move
search budget once it switches to search. Both opponents use a short pause
for draws and forced placements after drawing, and play forced passes,
immediate wins, and dominoes placements without a fixed wait.

Use `npm --prefix web run build` to produce `web/dist`, including the
service worker and its list of offline assets. To test installation and
offline play locally, run `npm --prefix web run preview` after building
with both engine bundles in place. Visit once online to let the service
worker cache the build, then close and reopen it offline. The development
server skips service worker registration. When a new release is ready,
choose **Update app** in the hamburger menu.

With the
`gh-pages` branch checked out as a sibling worktree at `../bonefish-pages`,
run `bash web/deploy-pages.sh --dry-run` to preview the deployment or
`bash web/deploy-pages.sh` to publish. Set `GH_PAGES_WORKTREE` for a
different path. The script preserves the custom-domain file.

### Run paired bot matches

Build the native Release bot before running a match.

```sh
cmake -S cpp -B cpp/build/release -DCMAKE_BUILD_TYPE=Release
cmake --build cpp/build/release --parallel
```

Compare C++ depth 15 to Scala with 30 seconds each for Scala inference and
move search. The last two arguments are the pair count and first deal seed.

```sh
sbt -J-Xmx4G 'runMain BotMatch ./cpp/build/release/dominoes_match_bot 15 30 30 1 42'
```

Compare two C++ bots with depth ceilings of 15 and 68, a 60-second move cap,
and one seat-swapped pair starting at seed 48.

```sh
sbt 'runMain CppDepthMatch ./cpp/build/release/dominoes_match_bot 15 68 60 1 48'
```

The runners print the scoreboard and paths to separate decision logs under
`target/bot-match-logs` by default. After the seed, `CppDepthMatch` accepts
a log directory, both breadths, the second bot's move budget, worker count,
and both inference budgets. You can also append three exported neural weight
files in opening, midgame, and late order to use neural search for the first bot.

### Train and evaluate models

The [training guide](training/README.md) covers generating labels, comparing
architectures on held-out deal seeds, benchmarking move ordering, and
exporting the weights. The [sample games](games_vs_greedy/) illustrate the
original Scala bot's play. The [engine port notes](game_engine_rewrite_plan.md)
explain how to regenerate the Scala parity fixtures.
[Potential improvements](potential_improvements.md) tracks follow-up experiments.
