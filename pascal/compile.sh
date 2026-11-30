#!/bin/bash
# compile.sh [--tp] prog.pas [prog.s32x [unit.pas ...]] -- a Pascal program
# through p7, assembled and linked with p7's run-time and the C library,
# and with any segments named after it (units compiled the same way).
# --tp: the program is Turbo Pascal (docs/plans/turbo.md); p7 is told so by
# a {$MODE TURBO} put before its first line, as TP itself refuses one.  P7= names the compiler:
# by default out/p7, the host build; a .s32x (selfhost.sh's out/p7.s32x)
# runs on the DBT.
set -euo pipefail
P="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(dirname "$P")"
TP=0
if [ "${1:-}" = --tp ]; then TP=1; shift; fi
SRC="${1:?usage: compile.sh [--tp] prog.pas [prog.s32x [unit.pas ...]]}"
OUTX="${2:-${SRC%.*}.s32x}"
shift; [ $# -gt 0 ] && shift
P7="${P7:-}"
if [ -z "$P7" ]; then
    bash "$P/build.sh"
    P7="$P/out/p7"
fi
WORK="$(mktemp -d "${TMPDIR:-/tmp}/p7.XXXXXX")"
trap 'rm -rf "${WORK:?}"' EXIT
# P7 may be the self-hosted compiler, a .s32x run on the DBT
p7() {
    case "$P7" in
        *.s32x) "${DBT:-$ROOT/tools/dbt/slow32-dbt}" "$P7" "$1" "$2" || true ;;
        *) "$P7" "$1" "$2" || true ;;
    esac
    [ "$(tail -1 "$2" 2>/dev/null)" = "# p7: 0 errors" ] || exit 1
    "$ROOT/tools/assembler/slow32asm" "$2" "${2%.s}.s32o" >/dev/null
}
if [ $TP = 1 ]; then
    { printf '{$MODE TURBO}'; cat "$SRC"; } > "$WORK/turbo.pas"
    SRC="$WORK/turbo.pas"
fi
p7 "$SRC" "$WORK/prog.s"
objs=()
i=0
for u in "$@"; do
    i=$((i + 1))
    p7 "$u" "$WORK/unit$i.s"
    objs+=("$WORK/unit$i.s32o")
done
"$ROOT/tools/linker/s32-ld" --mmio 64K --stack-size 64M --heap-size 16M -o "$OUTX" \
    "$ROOT/runtime/crt0.s32o" "$WORK/prog.s32o" ${objs[@]+"${objs[@]}"} \
    "$P/out/p7rt.s32o" "$ROOT/runtime/libc_mmio.s32a" "$ROOT/runtime/libs32.s32a"
