#!/bin/bash
# selfhost.sh -- p7 compiles itself.  The host build (out/p7, from FPC)
# compiles p7.pas: generation 1.  Assembled and linked, that is out/p7.s32x,
# which compiles p7.pas on the DBT: generation 2, which must be the same
# bytes as generation 1.  Assembled again it compiles p7.pas: generation 3,
# the same bytes again.  Then out/p7.s32x is a p7 owing nothing to FPC
# but its first step.  Last, the two compilers must agree on every other
# program at hand -- tests/, and Pascal-P5's PAT and PRT when they are
# there (P5=, as for tests/run-pat.sh): the same assembly, the same
# messages.  ENGINE= runs the generations on another engine.
set -euo pipefail
P="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(dirname "$P")"
ENGINE="${ENGINE:-$ROOT/tools/dbt/slow32-dbt}"
S32_AS="${S32_AS:-$ROOT/tools/assembler/slow32asm}"
S32_LD="${S32_LD:-$ROOT/tools/linker/s32-ld}"
S32_RT="${S32_RT:-$ROOT/runtime}"
bash "$P/build.sh"
OUT="$P/out"
link() {
    "$S32_AS" "$1" "${1%.s}.s32o" > /dev/null
    "$S32_LD" --mmio 64K --stack-size 64M --heap-size 16M -o "$2" \
        "$S32_RT/crt0.s32o" "${1%.s}.s32o" "$OUT/p7rt.s32o" \
        "$S32_RT/libm.s32a" "$S32_RT/libc_mmio.s32a" "$S32_RT/libs32.s32a"
}
"$OUT/p7" "$OUT/p7.pas" "$OUT/gen1.s"
link "$OUT/gen1.s" "$OUT/p7.s32x"
"$ENGINE" "$OUT/p7.s32x" "$OUT/p7.pas" "$OUT/gen2.s"
cmp "$OUT/gen1.s" "$OUT/gen2.s" || { echo "selfhost: generation 2 differs from 1"; exit 1; }
link "$OUT/gen2.s" "$OUT/p7-2.s32x"
"$ENGINE" "$OUT/p7-2.s32x" "$OUT/p7.pas" "$OUT/gen3.s"
cmp "$OUT/gen2.s" "$OUT/gen3.s" || { echo "selfhost: generation 3 differs from 2"; exit 1; }
echo "selfhost: p7 compiles itself; generations 1, 2 and 3 are the same $(wc -l < "$OUT/gen1.s" | tr -d ' ') lines"
P5="${P5:-$HOME/refs/pascal-p5/p5}"
n=0; bad=0
for f in "$P"/tests/*/*.pas "$P5"/standard_tests/iso7185p*.pas; do
    [ -f "$f" ] || continue
    "$OUT/p7" "$f" "$OUT/host.s" > "$OUT/host.msg" 2>&1 || true
    "$ENGINE" "$OUT/p7.s32x" "$f" "$OUT/self.s" > "$OUT/self.msg" 2>&1 || true
    n=$((n + 1))
    if ! cmp -s "$OUT/host.s" "$OUT/self.s" || ! cmp -s "$OUT/host.msg" "$OUT/self.msg"; then
        echo "selfhost: the two compilers differ on $f"; bad=1
    fi
done
[ $bad = 0 ] || exit 1
echo "selfhost: the FPC build and out/p7.s32x agree on all $n programs"
