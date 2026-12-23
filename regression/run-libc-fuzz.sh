#!/bin/bash
# Random calls on both C libraries, the host's as the oracle: builds
# fuzz/libcfuzz.c with the host's compiler, with clang and runtime/, and with
# stage08 cc and its libc, and requires the same output of the three.  Beside
# run-libc-differential.sh, whose tests each ask what somebody thought of.
# Its first run (2026-12-22) had both libraries wrong in the same places:
# "%.40d" without its zeros, a failed fseek losing what was read ahead,
# scanf's %f rounded twice (runtime ISSUES).
#
#     run-libc-fuzz.sh [SEEDS [FIRST [KINDS]]]      4000 1; ~15 s
#
# After a change to either library.  Exit 1 on a difference, with the seed
# (the "#seed.kind" line above it); 2 if something needed is missing.
set -uo pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"; ROOT="$(cd "$HERE/.." && pwd)"
SEEDS="${1:-4000}"; FIRST="${2:-1}"; KINDS="${3:-01234567}"; JOBS="${JOBS:-8}"
BIN="${LLVM_BIN:-$HOME/llvm-project/build/bin}"
DBT="$ROOT/tools/dbt/slow32-dbt"; [ -x "$DBT" ] || DBT="$ROOT/tools/emulator/slow32-fast"
CC="$ROOT/selfhost/stage08/cc.s32x"; L="$ROOT/selfhost/stage08/lib"; SRC="$HERE/fuzz/libcfuzz.c"
AS="$ROOT/tools/assembler/slow32asm"; LD="$ROOT/tools/linker/s32-ld"; AR="$ROOT/tools/utilities/s32-ar"
for f in "$BIN/clang" "$BIN/llc" "$DBT" "$CC" "$L/crt0.s32o" "$AS" "$LD" "$AR"; do
    [ -e "$f" ] || { echo "run-libc-fuzz: missing $f" >&2; exit 2; }
done
W="$(mktemp -d)"; trap 'rm -rf "$W"' EXIT
export TZ="${LIBC_TEST_TZ:-America/Chicago}"
no() { echo "run-libc-fuzz: the $1 side did not build" >&2; tail -5 "$W/log" >&2; exit 2; }
"${HOSTCC:-cc}" -std=gnu99 -D_GNU_SOURCE -w -o "$W/host" "$SRC" > "$W/log" 2>&1 || no host
{ "$BIN/clang" -w -target slow32-unknown-none -S -emit-llvm -O2 -I"$ROOT/runtime/include" "$SRC" -o "$W/c.ll" &&
  "$BIN/llc" -mtriple=slow32-unknown-none -O2 "$W/c.ll" -o "$W/c.s" && "$AS" "$W/c.s" "$W/c.s32o" &&
  "$LD" -o "$W/runtime.s32x" --mmio 64K "$ROOT/runtime/crt0.s32o" "$W/c.s32o" "$ROOT/runtime/libm.s32a" \
      "$ROOT/runtime/libc_mmio.s32a" "$ROOT/runtime/libs32.s32a"; } > "$W/log" 2>&1 || no clang
{ find "$L" -name '*.s32o' ! -name crt0.s32o -print0 | xargs -0 "$AR" rc "$W/libc.s32a" &&
  "$DBT" "$CC" "-I$ROOT/selfhost/stage08/include" "$SRC" "$W/s.s" && "$AS" "$W/s.s" "$W/s.s32o" &&
  "$LD" -o "$W/stage08.s32x" --mmio 64K "$L/crt0.s32o" "$W/s.s32o" "$W/libc.s32a"; } > "$W/log" 2>&1 || no stage08
step=$(( (SEEDS + JOBS - 1) / JOBS ))
for ((i = 0; i < JOBS; i++)); do
    (   mkdir "$W/$i" && cd "$W/$i" || exit
        a=$((FIRST + i * step)); b=$((a + step)); [ $b -gt $((FIRST + SEEDS)) ] && b=$((FIRST + SEEDS))
        "$W/host" $a $b "$KINDS" > host.out 2>&1
        for k in runtime stage08; do
            timeout 300 "$DBT" "$W/$k.s32x" $a $b "$KINDS" < /dev/null 2>&1 | grep -av '^HALT' > $k.out
        done ) &
done
wait
bad=0
for k in runtime stage08; do
    n=0
    for ((i = 0; i < JOBS; i++)); do
        d=$(diff -a "$W/$i/host.out" "$W/$i/$k.out" | grep -ac '^[<>]'); n=$((n + d))
        [ "$d" -gt 0 ] && [ $bad -lt 5 ] && { bad=$((bad + 1)); diff -a -U40 "$W/$i/host.out" "$W/$i/$k.out" | grep -a '^ #\|^[-+]' | grep -a -B1 '^[-+][^-+]' | head -8 | cut -c1-300; }
    done
    echo "$k: $(cat "$W"/*/host.out | wc -l | tr -d ' ') lines, $n that differ from the host's"
done
[ $bad -eq 0 ]
