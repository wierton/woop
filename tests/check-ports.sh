#!/usr/bin/env bash
# Compare the actual generated port declarations, including widths and directions.
set -euo pipefail
cd "$(dirname "$0")/.."
out=output/ports
mkdir -p "$out"
for target in verilator loongson zedboard; do
    top=${target}_top
    rtl=output/$target/$top.sv
    make UNCORE="$target" "$rtl"
    verilator --lint-only -Wno-lint --top-module "$top" "$rtl"
    awk -v top="$top" '
        $1 == "module" && $2 == top "(" { ports=1 }
        ports && /\);/ { exit }
        ports && /io_[id]mem_/ {
            sub(/\/\/.*/, "")
            sub(/[[:space:]]*$/, "")
            print
        }
    ' "$rtl" > "$out/$target"
    for port in imem dmem; do
        for signal in araddr arlen rlast awaddr awlen wlast wstrb bresp; do
            grep -qw "io_${port}_$signal" "$out/$target"
        done
    done
    diff -u "$out/verilator" "$out/$target"
done
echo "AXI4 top-level ports match"
