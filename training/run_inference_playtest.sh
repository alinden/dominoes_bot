#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 4 || ! $1 =~ ^[1-9][0-9]{0,8}$ || ! $2 =~ ^[1-9][0-9]{0,9}$ || ! $3 =~ ^[1-9][0-9]{0,8}$ ]]; then
    printf 'Usage: %s PAIRS FIRST_SEED WORKERS NEW_OUTPUT_DIR\n' "$0" >&2
    exit 2
fi

pairs=$1
seed=$2
workers=$3
output=$4
if (( seed + pairs - 1 > 4294967295 )); then
    printf '%s\n' 'The requested seed range exceeds the 32-bit deal seed space.' >&2
    exit 2
fi

source_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
models=$source_dir/web/public/engine/immediate
weights=$source_dir/checkpoint/selected.weights
fixture=$source_dir/checkpoint/selected.fixture
mkdir "$output"
output=$(cd "$output" && pwd)
cd "$source_dir"

cmake -S cpp -B "$output/build" -DCMAKE_BUILD_TYPE=Release -DBUILD_TESTING=OFF
cmake --build "$output/build" --target dominoes_inference_match --parallel "$workers"
runner=$output/build/dominoes_inference_match
"$runner" verify "$weights" "$fixture" | tee "$output/native-verification.log"

if command -v sha256sum >/dev/null; then
    hash=(sha256sum)
else
    hash=(shasum -a 256)
fi
seq "$seed" "$((seed + pairs - 1))" > "$output/seeds.txt"
{
    cat SOURCE_REVISION
    printf '250 Standard | %s pairs | seeds %s–%s | %s concurrent pairs | one search worker per bot\n' \
        "$pairs" "$seed" "$((seed + pairs - 1))" "$workers"
    printf '%s\n' 'Fast Bayes vs 32-unit GRU | all eligible placements | full-distribution sampling | 10s opening | 2s non-opening'
    "${hash[@]}" "$runner" "$weights" "$models"/{opening.weights,specialist.weights,late.weights,win-probability.txt}
} > "$output/manifest.log"

printf 'Match running. Results are written to %s/results.csv\n' "$output"
"$runner" "$models" "$weights" "$weights" "$pairs" "$workers" "$output/seeds.txt" \
    --all-placements "$output/inference-timing.csv" > "$output/results.csv"

awk -F, -v expected="$pairs" '
    NR > 1 {
        if (NF != 9 || ($2 != 0 && $2 != 1) || seen[$1, $2]++) bad = 1
        count[$1]++
    }
    END {
        if (NR != 2 * expected + 1) bad = 1
        for (seed in count) if (count[seed] != 2) bad = 1
        exit bad
    }
' "$output/results.csv"

tar -czf "$output/results.tar.gz.partial" -C "$output" \
    results.csv inference-timing.csv seeds.txt manifest.log native-verification.log
mv "$output/results.tar.gz.partial" "$output/results.tar.gz"
printf 'Copy this file back: %s/results.tar.gz\n' "$output"
