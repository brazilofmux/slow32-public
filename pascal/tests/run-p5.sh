#!/bin/bash
# run-p5.sh -- Pascal-P5 built by p7: its compiler (pcom.pas, 6,837 lines)
# and interpreter (pint.pas, 3,237), both after P5's own preprocessing for
# a 32-bit machine.  The p7-built pcom compiles the PAT; the p7-built pint
# runs it; the run must print P5's own recorded output, all of it, P5's
# version line aside (the recording says 1.4.x, this checkout 1.4).
#
# P5= as for run-pat.sh (exit 2 without it); P7= the compiler under test
# (out/p7.s32x for the self-hosted one); ENGINE= the engine.
set -uo pipefail
T="$(cd "$(dirname "$0")" && pwd)"
P="$(dirname "$T")"
ROOT="$(dirname "$P")"
P5="${P5:-$HOME/refs/pascal-p5/p5}"
ENGINE="${ENGINE:-$ROOT/tools/dbt/slow32-dbt}"
GOLD="$P5/gpc/bit32/standard_tests/iso7185pat.cmp"
if [ ! -f "$P5/source/pcom.pas" ] || [ ! -f "$GOLD" ]; then
    echo "run-p5.sh: no Pascal-P5 at $P5 (set P5=)" >&2
    exit 2
fi
bash "$P/build.sh" || exit 1
WORK="$(mktemp -d "${TMPDIR:-/tmp}/p7p5.XXXXXX")"
trap 'rm -rf "${WORK:?}"' EXIT
cd "$WORK"
for f in pcom pint; do
    (cd "$P5/source" && cpp -P -nostdinc -traditional-cpp -DWRDSIZ32 $f.pas) > $f.pas 2> /dev/null
    if ! P7="${P7:-$P/out/p7}" "$P/compile.sh" $f.pas $f.s32x > $f.msg 2>&1; then
        echo "FAIL: p7 does not compile P5's $f"; cat $f.msg; exit 1
    fi
done
cp "$P5/standard_tests/iso7185pat.pas" "$P5/standard_tests/iso7185pat.inp" .
"$ENGINE" pcom.s32x iso7185pat.pas pat.p5 > pcom.lst 2>&1
if ! grep -q "Errors in program: 0" pcom.lst; then
    echo "FAIL: P5's compiler, built by p7, on the PAT"; tail -20 pcom.lst; exit 1
fi
"$ENGINE" pint.s32x pat.p5 pat.prr < iso7185pat.inp > pint.out 2> pint.err
rc=$?
if [ $rc = 0 ] && cmp -s <(sed 1d pint.out) <(sed 1d "$GOLD"); then
    echo "P5 built by p7: the PAT through its compiler and interpreter prints P5's own $(wc -l < "$GOLD" | tr -d ' ') lines"
    exit 0
fi
echo "FAIL: P5 built by p7, exit $rc"; cat pint.err; diff pint.out "$GOLD" | head -40
exit 1
