#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 4 && $# != 5 ]]; then
    printf 'Usage: %s GAMES FIRST_SEED WORKERS NEW_OUTPUT_DIR [immediate|finish-round]\n' "$0" >&2
    exit 2
fi

games=$1
seed=$2
workers=$3
output=$4
ending=${5:-immediate}
case "$ending" in
    immediate) rule_name=Standard ;;
    finish-round) rule_name='Finish Round' ;;
    *) printf '%s\n' 'Expected immediate or finish-round.' >&2; exit 2 ;;
esac
if [[ ! $games =~ ^[1-9][0-9]*$ || ! $seed =~ ^[1-9][0-9]*$ || ! $workers =~ ^[1-9][0-9]*$ ]]; then
    printf '%s\n' 'Game count, first seed, and worker count must be positive integers.' >&2
    exit 2
fi
if (( ${#seed} > 10 || ${#games} > 9 || seed + games - 1 > 4294967295 )); then
    printf '%s\n' 'The requested seed range exceeds the 32-bit deal seed space.' >&2
    exit 2
fi

source_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
models=$source_dir/web/public/engine
if [[ $ending == immediate ]]; then models=$models/immediate; fi
mkdir "$output"
output=$(cd "$output" && pwd)

printf 'Building the self-play recorder in %s\n' "$output/build"
cmake -S "$source_dir/cpp" -B "$output/build" -DCMAKE_BUILD_TYPE=Release -DBUILD_TESTING=OFF
cmake --build "$output/build" --target dominoes_self_play --parallel "$workers"
recorder=$output/build/dominoes_self_play

if command -v sha256sum >/dev/null; then
    hash=(sha256sum)
else
    hash=(shasum -a 256)
fi

{
    if [[ -f $source_dir/SOURCE_REVISION ]]; then cat "$source_dir/SOURCE_REVISION"; fi
    printf 'Fast vs Fast | 250 %s | games=%s | seeds=%s–%s | workers=%s\n' \
        "$rule_name" "$games" "$seed" "$((seed + games - 1))" "$workers"
    printf '%s\n' '10s opening | 2s non-opening | standard Fast inference'
    date -u +recording_start=%FT%TZ
    "${hash[@]}" "$recorder" "$models"/{opening.weights,specialist.weights,late.weights,win-probability.txt}
} > "$output/manifest.log"

printf 'Recording %s games starting at seed %s. Progress is written to %s/timing.csv\n' \
    "$games" "$seed" "$output"
"$recorder" record "$models" "$output/games" "$games" "$seed" "$workers" 2 "$ending" > "$output/timing.csv"
"$recorder" replay "$output/games" | tee "$output/replay.log"

tar -czf "$output/results.tar.gz.partial" -C "$output" games manifest.log timing.csv replay.log
mv "$output/results.tar.gz.partial" "$output/results.tar.gz"
printf 'Copy this file back to the training machine: %s/results.tar.gz\n' "$output"
