#!/bin/bash
# build.sh -- p7 from its parts: out/p7.pas, then out/p7 built by the host's
# Free Pascal in ISO mode (the seed), and the run-time out/p7rt.s32o.
set -euo pipefail
P="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(dirname "$P")"
OUT="$P/out"
S32_AS="${S32_AS:-$ROOT/tools/assembler/slow32asm}"
S32_RT_INCLUDE="${S32_RT_INCLUDE:-$ROOT/runtime/include}"
mkdir -p "$OUT"
S="$P/src"
# The S/370 port keeps p7's source in 80-column card images on MVS,
# where columns 73-80 belong to sequence numbers (ISPF NUM, IEBUPDTE):
# no line of it passes column 72.  Nor of the units, which go there too.
long="$(awk 'length($0) > 72 { print FILENAME ":" FNR }' "$S"/*.pas "$S"/s32/*.pas "$P"/units/*.pas)"
if [ -n "$long" ]; then
    echo "build.sh: source lines past column 72 (the port's card images):"; echo "$long"
    exit 1
fi
cat "$S/head.pas" "$S/s32/const.pas" "$S/types.pas" "$S/s32/type.pas" \
    "$S/vars.pas" "$S/s32/var.pas" "$S/scan.pas" "$S/s32/gen.pas" \
    "$S/parse.pas" > "$OUT/p7.pas.new"
if ! cmp -s "$OUT/p7.pas.new" "$OUT/p7.pas" 2>/dev/null || [ ! -x "$OUT/p7" ]; then
    mv "$OUT/p7.pas.new" "$OUT/p7.pas"
    # -Cr -Co: FPC checks p7's ranges and overflows.  Not -gt (fill locals
    # with garbage): with it, FPC 3.2.2 on aarch64 breaks the non-local goto
    # by which an error leaves (illegal instruction).
    (cd "$OUT" && fpc -Miso -Sa -Cr -Co -O1 -gl -vew -op7 p7.pas >"$OUT/fpc.log" 2>&1) || {
        cat "$OUT/fpc.log"; exit 1; }
else
    rm -f "$OUT/p7.pas.new"
fi
# P7_SEED_ONLY=1: the host compiler alone (an image's FPC stage, no clang)
[ "${P7_SEED_ONLY:-0}" = 1 ] && exit 0
CLANG="${CLANG:-$HOME/llvm-project/build/bin/clang}"
LLC="${LLC:-$HOME/llvm-project/build/bin/llc}"
if [ ! -f "$OUT/p7rt.s32o" ] || [ "$P/runtime/p7rt.c" -nt "$OUT/p7rt.s32o" ]; then
    "$CLANG" -target slow32-unknown-none -S -emit-llvm -O2 -I"$S32_RT_INCLUDE" \
        "$P/runtime/p7rt.c" -o "$OUT/p7rt.ll"
    "$LLC" -mtriple=slow32-unknown-none "$OUT/p7rt.ll" -o "$OUT/p7rt.s"
    "$S32_AS" "$OUT/p7rt.s" "$OUT/p7rt.s32o" >/dev/null
fi
