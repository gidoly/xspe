#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# Run vkcost into results/<date>, with nvidia-smi sampling the clocks every 250 ms (when it exists).
# usage: run.sh VKCOST_BINARY [OUT_DIR] [vkcost options...]
set -eu
bin=$1; shift
out=${1:-results/$(date +%Y-%m-%d)}; [ $# -gt 0 ] && shift
mkdir -p "$out"
smi=
if command -v nvidia-smi >/dev/null 2>&1; then
    nvidia-smi --query-gpu=timestamp,clocks.gr,clocks.sm,clocks.mem,pstate,temperature.gpu,power.draw,utilization.gpu \
        --format=csv -lms 250 > "$out/clocks.csv" &
    smi=$!
fi
start=$(date +%s)
rc=0
"$bin" --out "$out" "$@" 2> "$out/progress.txt" || rc=$?
echo "exit $rc, $(( $(date +%s) - start )) s" > "$out/run.txt"
[ -n "$smi" ] && kill "$smi"
exit $rc
