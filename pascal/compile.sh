#!/bin/bash
# compile.sh prog.pas [prog.s32x] -- a Pascal program through p7, assembled
# and linked with p7's run-time and the C library.  P7= names the compiler:
# by default out/p7, the host build; a .s32x (selfhost.sh's out/p7.s32x)
# runs on the DBT.
set -euo pipefail
P="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(dirname "$P")"
SRC="${1:?usage: compile.sh prog.pas [prog.s32x]}"
OUTX="${2:-${SRC%.*}.s32x}"
P7="${P7:-}"
if [ -z "$P7" ]; then
    bash "$P/build.sh"
    P7="$P/out/p7"
fi
WORK="$(mktemp -d "${TMPDIR:-/tmp}/p7.XXXXXX")"
trap 'rm -rf "${WORK:?}"' EXIT
# P7 may be the self-hosted compiler, a .s32x run on the DBT
case "$P7" in
    *.s32x) "${DBT:-$ROOT/tools/dbt/slow32-dbt}" "$P7" "$SRC" "$WORK/prog.s" || true ;;
    *) "$P7" "$SRC" "$WORK/prog.s" || true ;;
esac
if [ "$(tail -1 "$WORK/prog.s" 2>/dev/null)" != "# p7: 0 errors" ]; then
    exit 1
fi
"$ROOT/tools/assembler/slow32asm" "$WORK/prog.s" "$WORK/prog.s32o" >/dev/null
"$ROOT/tools/linker/s32-ld" --mmio 64K --stack-size 64M --heap-size 16M -o "$OUTX" \
    "$ROOT/runtime/crt0.s32o" "$WORK/prog.s32o" "$P/out/p7rt.s32o" \
    "$ROOT/runtime/libc_mmio.s32a" "$ROOT/runtime/libs32.s32a"
