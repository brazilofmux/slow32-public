#!/bin/bash
# run-prt.sh [--update] [NAME ...] -- the Pascal Rejection Test: Pascal-P5's
# iso7185prt*.pas, each a program ISO 7185 says is in error, through p7.
#
# Each is classed by what P5 did with it: C, P5 refused it at compile time;
# R, P5 stopped it at run time; N, P5 let it run (an error ISO lets an
# implementation leave undetected).  And by what p7 does: REFUSED, RTERR (it
# compiles and stops with an error), RUNS (it compiles and runs to the end),
# or P7CRASH (p7 itself fails).  p7 detects the error when it refuses, or
# stops at run time.
#
# The verdicts are recorded in prt-verdicts.txt; the run fails when a test
# p7 detected stops being detected, and names those that started to be
# (--update records them).  P5= as for run-pat.sh; exit 2 without it.
set -uo pipefail
T="$(cd "$(dirname "$0")" && pwd)"
P="$(dirname "$T")"
ROOT="$(dirname "$P")"
P5="${P5:-$HOME/refs/pascal-p5/p5}"
ENGINE="${ENGINE:-$ROOT/tools/dbt/slow32-dbt}"
ST="$P5/standard_tests"
[ -d "$ST" ] || { echo "run-prt.sh: no Pascal-P5 at $P5 (set P5=)" >&2; exit 2; }
UPDATE=0
if [ "${1:-}" = --update ]; then UPDATE=1; shift; fi
bash "$P/build.sh" || exit 1
WORK="$(mktemp -d "${TMPDIR:-/tmp}/p7prt.XXXXXX")"
trap 'rm -rf "${WORK:?}"' EXIT
OUT="$WORK/verdicts"
: > "$OUT"
for src in "$ST"/iso7185prt*.pas; do
    n="$(basename "${src%.pas}")"
    if [ $# -gt 0 ]; then
        hit=0; for a in "$@"; do [ "$a" = "$n" ] && hit=1; done
        [ $hit = 1 ] || continue
    fi
    if ! grep -q "Errors in program: 0" "$ST/$n.ecp" 2>/dev/null; then cls=C
    elif grep -q "Runtime error" "$ST/$n.cmp" 2>/dev/null; then cls=R
    else cls=N; fi
    cp "$src" "$WORK/t.pas"
    case "${P7:-}" in
        *.s32x) "$ENGINE" "$P7" "$WORK/t.pas" "$WORK/t.s" > "$WORK/msg" 2>&1 ;;
        *) "$P/out/p7" "$WORK/t.pas" "$WORK/t.s" > "$WORK/msg" 2>&1 ;;
    esac
    rc=$?
    last="$(tail -1 "$WORK/t.s" 2>/dev/null)"
    # 8: p7 refused it (and left no assembler); 0: compiled
    if [ $rc -eq 8 ] && grep -q '^p7: line [0-9]*: ' "$WORK/msg"; then
        got=REFUSED
    elif [ $rc -ne 0 ] || [ "$last" != "# p7: 0 errors" ]; then
        got=P7CRASH
    else
        if ! "$ROOT/tools/assembler/slow32asm" "$WORK/t.s" "$WORK/t.s32o" > /dev/null 2>&1 ||
           ! "$ROOT/tools/linker/s32-ld" --mmio 64K --stack-size 64M --heap-size 16M \
                -o "$WORK/t.s32x" "$ROOT/runtime/crt0.s32o" "$WORK/t.s32o" \
                "$P/out/p7rt.s32o" "$ROOT/runtime/libm.s32a" "$ROOT/runtime/libc_mmio.s32a" \
                "$ROOT/runtime/libs32.s32a" > /dev/null 2>&1; then
            got=ASMFAIL
        else
            inp=/dev/null; [ -f "$ST/$n.inp" ] && inp="$ST/$n.inp"
            (cd "$WORK" && timeout 10 "$ENGINE" t.s32x < "$inp" > /dev/null 2>&1)
            r=$?
            if [ $r = 0 ]; then got=RUNS; elif [ $r = 124 ]; then got=HANG; else got=RTERR; fi
        fi
    fi
    printf '%s %s %s %s\n' "$n" "$cls" "$got" "$(head -1 "$WORK/msg" | cut -c1-90)" >> "$OUT"
done
awk '{c[$2" "$3]++} END {for (k in c) print c[k], k}' "$OUT" | sort -k2
V="$T/prt-verdicts.txt"
if [ $UPDATE = 1 ] || [ ! -f "$V" ]; then
    if [ $# -eq 0 ]; then cp "$OUT" "$V"; echo "recorded $V"; fi
    exit 0
fi
bad=0
while read -r n cls got rest; do
    old="$(awk -v n="$n" '$1 == n {print $3}' "$V")"
    det() { [ "$1" = REFUSED ] || [ "$1" = RTERR ]; }
    if det "$old" && ! det "$got"; then echo "WORSE $n: was $old, now $got $rest"; bad=1
    elif ! det "$old" && det "$got"; then echo "better $n: was $old, now $got"; fi
done < "$OUT"
exit $bad
