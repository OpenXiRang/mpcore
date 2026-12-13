#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
O=$(realpath -m "${1:-build/verify}")
rm -rf "$O"; mkdir -p "$O"
verilator --binary --assert -Wall -Wno-DECLFILENAME -Wno-UNUSEDSIGNAL -Mdir "$O/obj" --top-module mpcore_tb rtl/mpcore_top.sv htest/mpcore_tb.sv
"$O/obj/Vmpcore_tb" | tee "$O/verify.log"
grep -q '^PASS mpcore:' "$O/verify.log"
