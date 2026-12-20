#!/bin/bash
# run-kit-s32kcc.sh -- docker/bin/s32kcc, the kit's C driver, over what
# the C manual's chapter 2 says it does: one source and several, .s and
# objects and archives among them, -c, -I and -D, -L and -l, the
# linker's sizes, warnings shown, errors and refusals with their exit
# status.
#
#   KIT=/opt/slow32/kit ./run-kit-s32kcc.sh     # a kit (the image's)
#   ./run-kit-s32kcc.sh                         # one laid out from the
#                                               # tree's selfhost/stage08
#
# EMU is the engine (default slow32-dbt, found on PATH or in the tree).
# Exit 0 when every check passes; 2 when no kit can be found.
set -u
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
S32KCC="${S32KCC:-$ROOT/docker/bin/s32kcc}"   # the driver under test
W="$(mktemp -d "${TMPDIR:-/tmp}/kit-s32kcc.XXXXXX")"
trap 'rm -rf "$W"' EXIT
if [ -z "${EMU:-}" ]; then
    EMU="$(command -v slow32-dbt || echo "$ROOT/tools/dbt/slow32-dbt")"
fi
export EMU
if [ -z "${KIT:-}" ]; then
    # the kit's layout, from the tree (scripts/build-kit.sh makes the same)
    S8="$ROOT/selfhost/stage08"
    for f in cc s32-as s32-ld s32-ar; do
        [ -f "$S8/$f.s32x" ] || { echo "missing $S8/$f.s32x (make -C selfhost/stage08)" >&2; exit 2; }
    done
    KIT="$W/kit"
    mkdir -p "$KIT/selfhost"
    for f in cc s32-as s32-ld s32-ar; do ln -s "$S8/$f.s32x" "$KIT/$f.s32x"; done
    ln -s "$S8/include" "$KIT/selfhost/include"
    cp "$S8/lib/crt0.s32o" "$KIT/selfhost/"
    bash "$S8/kit-archives.sh" "$S8/lib" "$KIT/selfhost" "$EMU" "$KIT/s32-ar.s32x" || exit 2
fi
[ -f "$KIT/cc.s32x" ] || { echo "no kit at $KIT" >&2; exit 2; }
export KIT

pass=0; fail=0
check() {   # check NAME STATUS
    if [ "$2" = 0 ]; then pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL: $1"; fi
}
kcc() { bash "$S32KCC" "$@"; }

cd "$W"
mkdir src inc lib
cat > src/stats.h <<'E'
struct stats { double mean; long long sum; int n; };
struct stats summarize(const int *v, int n);
E
cat > src/stats.c <<'E'
#include "stats.h"
struct stats summarize(const int *v, int n)
{
    struct stats s = { 0, 0, n };
    for (int i = 0; i < n; i++)
        s.sum += (long long)v[i] * v[i];
    s.mean = n ? (double)s.sum / n : 0;
    return s;
}
E
cat > src/main.c <<'E'
#include <stdio.h>
#include "stats.h"
#include <greeting.h>
int twice(int);
int main(void)
{
    int v[] = { 3, 1, 4, 1, 5, 9, 2, 6 };
    struct stats s = summarize(v, 8);
    printf("%s %d %lld %.3f %d %d\n", GREETING, s.n, s.sum, s.mean, twice(21), SCALE);
    return 0;
}
E
cat > src/twice.s <<'E'
    .text
    .globl twice
twice:
    add r1, r3, r3
    jalr r0, r31, 0
E
echo '#define GREETING "hello"' > inc/greeting.h
want="hello 8 173 21.625 42 3"

# several sources, a .s among them, -I and -D: the first names the program
out="$(kcc src/main.c src/stats.c src/twice.s -I inc -DSCALE=3 2>&1)"
[ "$out" = "main.s32x" ] && [ "$("$EMU" main.s32x)" = "$want" ]; check "several sources" $?
[ ! -e main.s ] && [ ! -e main.s32o ] && [ ! -e src/main.s ]; check "no work files left" $?

# -c makes objects here; objects link; -o names the program
kcc -c src/stats.c src/twice.s > c.out 2>&1
[ "$(cat c.out)" = "$(printf 'stats.s32o\ntwice.s32o')" ] && [ -f stats.s32o ] && [ -f twice.s32o ]; check "-c" $?
kcc -c src/main.c -Iinc -D SCALE=3 -o m.s32o > /dev/null 2>&1 && [ -f m.s32o ]; check "-c -o" $?
kcc m.s32o stats.s32o twice.s32o -o prog.s32x > /dev/null 2>&1 && [ "$("$EMU" prog.s32x)" = "$want" ]; check "objects link" $?

# an archive, by name and by -L/-l, in place among the files
"$EMU" "$KIT/s32-ar.s32x" rc lib/libstats.s32a stats.s32o twice.s32o > /dev/null 2>&1
kcc m.s32o lib/libstats.s32a -o a1.s32x > /dev/null 2>&1 && [ "$("$EMU" a1.s32x)" = "$want" ]; check "archive by name" $?
kcc m.s32o -L lib -lstats -o a2.s32x > /dev/null 2>&1 && [ "$("$EMU" a2.s32x)" = "$want" ]; check "-L -l" $?
kcc m.s32o -Llib -l stats -o a3.s32x > /dev/null 2>&1 && [ "$("$EMU" a3.s32x)" = "$want" ]; check "-Ldir -l name" $?

# the linker's sizes: 100 MB from a heap of 64 MB fails, of 200 MB does not
cat > big.c <<'E'
#include <stdlib.h>
int main(void) { return malloc(100 << 20) ? 0 : 3; }
E
kcc big.c > /dev/null 2>&1; "$EMU" big.s32x; [ $? = 3 ]; check "default heap" $?
kcc big.c --heap-size 200M -o big2.s32x > /dev/null 2>&1 && "$EMU" big2.s32x; check "--heap-size" $?
kcc big.c --heap-size 5000M -o big3.s32x > l.out 2>&1; [ $? = 1 ] && grep -q "bad --heap-size" l.out; check "a bad size refused" $?

# a warning is shown and the build goes on; an error stops it, status 1
printf 'char *f(const char *s)\n{\n    return s;\n}\nint main(void) { return 0; }\n' > w.c
kcc w.c > w.out 2> w.err; [ $? = 0 ] && grep -q "w.c:3: warning: conversion discards qualifiers" w.err && [ -f w.s32x ]; check "warning shown" $?
printf 'int main(void) { return x; }\n' > e.c
kcc e.c > e.out 2> e.err; [ $? = 1 ] && grep -q "e.c:1: error: undeclared identifier 'x'" e.err && [ ! -e e.s32x ]; check "error" $?
kcc src/main.c -I inc -DSCALE=3 -o u.s32x > u.out 2> u.err; [ $? = 1 ] && grep -q "unresolved symbol: summarize" u.err; check "link error shown" $?

# command lines it does not take
kcc -O2 w.c > /dev/null 2> r.err; [ $? = 2 ] && grep -q "unknown option -O2" r.err; check "unknown option" $?
kcc w.txt > /dev/null 2>&1; [ $? = 2 ]; check "unknown file" $?
kcc -c src/stats.c src/twice.s -o x.s32o > /dev/null 2>&1; [ $? = 2 ]; check "-c -o with two sources" $?
kcc -lstats > /dev/null 2>&1; [ $? = 2 ]; check "nothing to name the program" $?
kcc > /dev/null 2>&1; [ $? = 2 ]; check "no files" $?
kcc w.c -o > /dev/null 2>&1; [ $? = 2 ]; check "-o names nothing" $?

echo "s32kcc: $pass passed, $fail failed"
[ $fail = 0 ]
