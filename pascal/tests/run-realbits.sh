#!/bin/bash
# run-realbits.sh [SEED...] -- p7's real literals against Python's float(),
# bit for bit: gcreal (src/s32/gen.pas) converts decimal to the nearest
# double, ties to even, in exact integer arithmetic.  Each seed is the hard
# cases and 3,000 random literals (tests/realbits.py).  Seeds 1 2 3 4 by
# default.
set -uo pipefail
T="$(cd "$(dirname "$0")" && pwd)"
P="$(dirname "$T")"
ROOT="$(dirname "$P")"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/realbits.XXXXXX")"
trap 'rm -rf "${WORK:?}"' EXIT
[ $# -gt 0 ] || set -- 1 2 3 4
fail=0
for seed in "$@"; do
    python3 -I "$T/realbits.py" "$seed" "$WORK" || exit 1
    "$P/compile.sh" --tp "$WORK/RT.PAS" "$WORK/rt.s32x" || exit 1
    "${DBT:-$ROOT/tools/dbt/slow32-dbt}" "$WORK/rt.s32x" > "$WORK/got.txt"
    bad=$(paste -d'|' "$WORK/lits.txt" "$WORK/want.txt" "$WORK/got.txt" |
          awk -F'|' '$2 != $3' | wc -l | tr -d ' ')
    echo "run-realbits.sh: seed $seed: $bad wrong of $(wc -l < "$WORK/want.txt" | tr -d ' ')"
    if [ "$bad" != 0 ]; then
        paste -d'|' "$WORK/lits.txt" "$WORK/want.txt" "$WORK/got.txt" |
            awk -F'|' '$2 != $3' | head -5
        fail=1
    fi
done
exit $fail
