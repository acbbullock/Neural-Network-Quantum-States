#!/usr/bin/env bash
# Regenerates the data in this folder with the demo program.
#
# Usage: data/generate.sh PROGRAM [JOBS]
#
# PROGRAM is the built demo program, for example from
#   fpm build --compiler ifx --flag "-DNNQS_COARRAY -coarray=shared -coarray-num-images=4 -O2 -xHost"
# JOBS is how many runs of the field sweep go at once (default 4).
#
# It trains five things:
#   - the two chains of the README's training curves (128 spins, 128 hidden units, J = 0.5), one in each phase: B = 0.45
#     and B = 0.8. training/energies_B*.csv
#   - the program's default, an antiferromagnetic chain (1024 spins, J = -0.5, B = 0.1): energies_A.csv,
#     correlations_A.csv.gz
#   - a ferromagnetic chain (1000 spins, J = 0.5, B = 0.1): energies_F.csv, correlations_F.csv.gz
#   - a sweep of the field B from 0.05 to 0.95 on a ferromagnetic chain of 64 spins with J = 0.5, which crosses the
#     quantum critical point at B = J: field_sweep/energies_B*.csv, and field_sweep/correlations.csv with each
#     site's correlation with the middle spin, averaged over the last 100 epochs. It uses 64 hidden units, as many as
#     spins, because with fewer the errors beyond B = J are several times larger
#   - a chain of 12 spins with J = 0.5 and B = 0.8, small enough to compare with the exact ground state on every
#     configuration: small_chain.npz, the trained network
# The networks of the long chains, network_A.npz and network_F.npz, are copied here too, but Git ignores them. The logs
# of the two long chains are collected in optimization_results.log.
# With JOBS = 4, everything takes about a minute on 16 cores with ifx 2026.3.
set -euo pipefail

prog=$(readlink -f "$1")
jobs=${2:-4}
data=$(dirname "$(readlink -f "$0")")
work=$(mktemp -d)
echo "Working in $work"

run() {
  # run DIR ARGS...: trains in its own folder, since the program writes to ./data and ./optimization_results.log
  local dir=$1; shift
  mkdir -p "$dir/data"
  (cd "$dir" && "$prog" "$@" > stdout.txt)
}

run "$work/A" &
run "$work/F" 1000 64 0.5 0.1 &
run "$work/small" 12 12 0.5 0.8 &
for B in 0.45 0.80; do run "$work/training/B$B" 128 128 0.5 "$B" & done

fields=$(seq -f '%.2f' 0.05 0.05 0.95)
export -f run; export prog work
printf '%s\n' $fields | xargs -P "$jobs" -I{} bash -c 'run "$work/sweep/B{}" 64 64 0.5 {}'
wait

mkdir -p "$data/training"
for B in 0.45 0.80; do cp "$work/training/B$B/data/energies_F.csv" "$data/training/energies_B$B.csv"; done
cp "$work"/A/data/energies_A.csv "$work"/F/data/energies_F.csv "$data"/
cp "$work"/A/data/network_A.npz "$work"/F/data/network_F.npz "$data"/
cp "$work"/small/data/network_F.npz "$data"/small_chain.npz
# The correlations hold every site at every epoch, about 15 MB each, and compress well.
gzip -9 -c "$work/A/data/correlations_A.csv" > "$data/correlations_A.csv.gz"
gzip -9 -c "$work/F/data/correlations_F.csv" > "$data/correlations_F.csv.gz"
cat "$work/A/optimization_results.log" "$work/F/optimization_results.log" > "$data/../optimization_results.log"

mkdir -p "$data/field_sweep"
echo 'B,site,correlation' > "$data/field_sweep/correlations.csv"
for B in $fields; do
  cp "$work/sweep/B$B/data/energies_F.csv" "$data/field_sweep/energies_B$B.csv"
  # Rows are sites and columns are epochs, after a header row: average each row over its last 100 columns.
  awk -F, -v B="$B" 'NR > 1 { s = 0; for (k = NF-99; k <= NF; k++) s += $k; printf "%s,%d,%.6f\n", B, NR-1, s/100 }' \
    "$work/sweep/B$B/data/correlations_F.csv" >> "$data/field_sweep/correlations.csv"
done
echo "Done. Raw output is in $work"
