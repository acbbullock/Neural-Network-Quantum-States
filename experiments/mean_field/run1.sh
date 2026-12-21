#!/usr/bin/env bash
# run1.sh TAG "SETTINGS" VARIANT n m J B epochs samples seed [dtau]: trains one machine in runs/, keeping its energies
# and correlations. SETTINGS are environment variables, listed in ../README.md. For a whole job list, six at a time:
#   xargs -P 6 -L 1 ./run1.sh < jobs/16_cap_scaling.txt
root=$(dirname "$(readlink -f "$0")"); tag=$1; settings=$2; variant=$3; shift 3
case $variant in *fsr) bin=trapfsr ;; *) bin=trap ;; esac                    # The job lists name the scratch builds used
d=$root/runs/${tag}_${variant}_n$1_m$2_B$4_e$5_s$7; mkdir -p "$d/data"; cd "$d" || exit 1
env $settings "$root/bin/$bin" "$@" > out.txt 2>&1
