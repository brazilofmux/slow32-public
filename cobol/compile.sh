#!/bin/bash
# compile.sh -- COBOL source(s), C source(s) and objects to a SLOW-32 executable.
#   ./compile.sh [-free|-fixed] [-std=85|-std=2002|-std=2014|-std=2023] [-dialect=mf] [-dialect=gnucobol] [-warn-74] [-warn-extensions] [-fixed-columns=bytes] [-fbinary-byteorder=native] [-fprofile-lines] [-D name=value]... main.cbl [sub.cbl ...] [x.c ...] [x.s32o ...] [-I dir]... [-o prog.s32x]
# The first .cbl is the main program; further .cbl are subprogram
# modules (-m); .c files are built by the SLOW-32 C toolchain, which is
# how dateutil.c joins gl030 (docs/lowering.md: one convention, the C
# ABI, so COBOL, C and Fortran link with no glue).  Run the result with
# tools/emulator/slow32-fast or tools/dbt/slow32-dbt.
set -eu
HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "$HERE/.." && pwd)"
fmt="-fixed"; std=""; cols=""; out=""; incs=""
mains=(); subs=(); cs=(); objs=()
while [ $# -gt 0 ]; do
    case "$1" in
        -free|-fixed) fmt="$1" ;;
        -std=*) std="$1" ;;
        -fixed-columns=*|-fbinary-byteorder=*|-fcomp1=*|-fno-hot-arith|-fno-loop-reg|-fno-avail-reg|-fno-native-items|-fnumproc=*|-fno-hir|-fprofile-lines|-dialect=*|-warn-74|-warn-extensions) cols="$cols $1" ;;
        -o) out="$2"; shift ;;
        -D) cols="$cols -D $2"; shift ;;               # a >>DEFINE ... PARAMETER value
        -D*) cols="$cols $1" ;;
        -I) incs="$incs -I$2"; shift ;;
        -I*) incs="$incs $1" ;;
        *.cbl) if [ ${#mains[@]} -eq 0 ]; then mains+=("$1"); else subs+=("$1"); fi ;;
        *.c) cs+=("$1") ;;
        *.s32o) objs+=("$1") ;;
        *) echo "compile.sh: what is $1?" >&2; exit 2 ;;
    esac
    shift
done
[ ${#mains[@]} -eq 1 ] || { echo "usage: compile.sh [-free|-fixed] main.cbl [sub.cbl ...] [x.c ...] [x.s32o ...] [-o prog.s32x]" >&2; exit 2; }
main="${mains[0]}"
[ -n "$out" ] || out="${main%.cbl}.s32x"
# Where the pieces are.  Defaults are the tree; the slow32:cobol image sets
# S32_COBC/S32_LIBCOB/S32_AS/S32_LD/S32_RT to its /opt/slow32 install (the
# same knobs cctool.sh and tests/run-tests.sh honour).
: "${S32_COBC:=$HERE/out/s32-cobc}"
: "${S32_LIBCOB:=$HERE/libcob/libcob.s32o}"
: "${S32_AS:=$ROOT/tools/assembler/slow32asm}"
: "${S32_LD:=$ROOT/tools/linker/s32-ld}"
: "${S32_RT:=$ROOT/runtime}"
[ -x "$S32_COBC" ] && [ -f "$S32_LIBCOB" ] || "$HERE/build.sh" >/dev/null
. "$HERE/cctool.sh"
base="${out%.s32x}"
link=()
# COBOL 2002 user-defined functions: every source's signatures first (the
# external repository, name.s32fn beside the output), so a caller finds a
# function defined in any of the files, whatever their order
if [ "$std" = "-std=2002" ] || [ "$std" = "-std=2014" ] || [ "$std" = "-std=2023" ]; then
    for f in "$main" "${subs[@]+"${subs[@]}"}"; do
        "$S32_COBC" $fmt $std $cols $incs -fnsig -o "$base.fnsig.s" "$f"
    done
fi
"$S32_COBC" $fmt $std $cols $incs -o "$base.s" "$main"
"$S32_AS" "$base.s" "$base.s32o" >/dev/null
link+=("$base.s32o")
i=0
for f in "${subs[@]+"${subs[@]}"}"; do
    i=$((i+1))
    "$S32_COBC" $fmt $std $cols $incs -m -o "$base-$i.s" "$f"
    "$S32_AS" "$base-$i.s" "$base-$i.s32o" >/dev/null
    link+=("$base-$i.s32o")
done
for f in "${cs[@]+"${cs[@]}"}"; do
    i=$((i+1))
    s32_cc_obj "$base-$i.s32o" "$f" $incs
    link+=("$base-$i.s32o")
done
# __muldi3 when the self-hosted cc compiled any of this; empty otherwise
builtins=$(s32_cc_builtins)
if [ -n "$builtins" ]; then link+=("$builtins"); fi
for f in "${objs[@]+"${objs[@]}"}"; do link+=("$f"); done
# The MMIO libc: files (fopen and friends) live only there, and the
# linker's --mmio gives the emulator the ring buffers to serve them.
# EXEC SQL (docs/esql.md): the SQL runtime and SQLite, and room for them
# -- only when a unit calls into it, so other programs stay as they were
: "${S32_ESQL:=$HERE/libcob/esql.s32o}"
sql=(); code=()
if grep -q "cob_sql_" "$base".s "$base"-*.s 2>/dev/null; then
    # sqlite/out is the LLVM build (sqlite/build.sh wants clang -target
    # slow32), so a machine with the tree but no LLVM has nothing there.
    # Fall back to the kit's prebuilt copy, the same way cctool.sh falls
    # back to the kit's cc.s32x; S32_KIT comes from it, sourced above.
    if [ -z "${S32_SQLITE:-}" ]; then
        if [ -f "$ROOT/sqlite/out/libsqlite3.s32a" ]; then
            S32_SQLITE="$ROOT/sqlite/out/libsqlite3.s32a"
        else
            S32_SQLITE="$S32_KIT/sqlite/libsqlite3.s32a"
        fi
    fi
    [ -f "$S32_SQLITE" ] || {
        echo "compile.sh: $main uses EXEC SQL and needs libsqlite3.s32a." >&2
        echo "  not at $ROOT/sqlite/out/ (sqlite/build.sh builds it; needs LLVM)" >&2
        echo "  nor at $S32_KIT/sqlite/ (the runtime kit)." >&2
        echo "  Set S32_SQLITE to the library, or S32_KIT to a kit that has it." >&2
        exit 1
    }
    sql=("$S32_ESQL" "$S32_SQLITE"); code=(--code-size 2M)
fi
# Locales (docs/plans/locale.md): the collation tables and the locale
# entries, 650 KB, only when a unit names a locale or calls a locale
# function -- the cob_loc_ entries are theirs alone
: "${S32_LOCALE:=$HERE/libcob/libcobloc.s32a}"
loc=()
if grep -q "cob_loc_" "$base".s "$base"-*.s 2>/dev/null; then loc=("$S32_LOCALE"); code+=(--rodata-size 2M); fi
"$S32_LD" --mmio 64K --stack-size 256K --heap-size 64M ${code[@]+"${code[@]}"} -o "$out" "$S32_RT/crt0.s32o" "${link[@]}" \
    "$S32_LIBCOB" ${sql[@]+"${sql[@]}"} ${loc[@]+"${loc[@]}"} "$S32_RT/libm.s32a" "$S32_RT/libc_mmio.s32a" "$S32_RT/libs32.s32a" >/dev/null
echo "$out"
