#!/usr/bin/env bash
# Builds the block-diagonal S ("trap") and the full S ("trapfsr") into ./bin. Usage: ./build.sh
set -euo pipefail
cd "$(dirname "$(readlink -f "$0")")"
mkdir -p bin
FLAGS="-O3 -march=native -ffree-line-length-none -fassociative-math -fno-signed-zeros -fno-trapping-math -fno-math-errno"
for v in trap:"" trapfsr:"-DFULL_SR"; do
  f="$FLAGS ${v#*:}"
  fpm-13 build --compiler gfortran --flag "$f" > /dev/null
  cp "$(fpm-13 run --compiler gfortran --flag "$f" --runner echo 2>/dev/null | grep 'app/nnqs$')" "bin/${v%%:*}"
done
ls bin
