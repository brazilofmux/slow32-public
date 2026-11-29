#!/bin/bash
# run-pat.sh -- the Pascal Acceptance Test (Pascal-P5's iso7185pat.pas, one
# program that goes through every feature of ISO 7185) compiled by p7, run
# on the DBT (ENGINE= to choose another), its output held to P5's own
# recorded run with 32-bit integers, P5's banner lines aside.
#
# The PAT is not in git: P5=<a Pascal-P5 checkout> (default
# ~/refs/pascal-p5/p5; git clone https://git.code.sf.net/p/pascalp5/code).
# Exit 2 if it is missing.
set -uo pipefail
T="$(cd "$(dirname "$0")" && pwd)"
P="$(dirname "$T")"
ROOT="$(dirname "$P")"
P5="${P5:-$HOME/refs/pascal-p5/p5}"
ENGINE="${ENGINE:-$ROOT/tools/dbt/slow32-dbt}"
PAT="$P5/standard_tests/iso7185pat.pas"
GOLD="$P5/gpc/bit32/standard_tests/iso7185pat.cmp"
if [ ! -f "$PAT" ] || [ ! -f "$GOLD" ]; then
    echo "run-pat.sh: no Pascal-P5 at $P5 (set P5=)" >&2
    exit 2
fi
bash "$P/build.sh" || exit 1
WORK="$(mktemp -d "${TMPDIR:-/tmp}/p7pat.XXXXXX")"
trap 'rm -rf "${WORK:?}"' EXIT
cp "$PAT" "$P5/standard_tests/iso7185pat.inp" "$WORK/"
cd "$WORK"
if ! P7="${P7:-$P/out/p7}" "$P/compile.sh" iso7185pat.pas pat.s32x > msg 2>&1; then
    echo "FAIL: p7 does not compile the PAT"; cat msg; exit 1
fi
"$ENGINE" pat.s32x < iso7185pat.inp > pat.out 2> pat.err
rc=$?
# P5's run starts with its banner and a blank line, and ends with a blank
# line and "program complete"
sed -e '1,5d' -e '$d' "$GOLD" | sed -e '$d' > gold
if [ $rc = 0 ] && cmp -s pat.out gold; then
    echo "PAT: $(wc -l < gold | tr -d ' ') lines, the same as P5's"
    exit 0
fi
echo "FAIL: PAT, exit $rc"; cat pat.err; diff pat.out gold | head -40
exit 1
