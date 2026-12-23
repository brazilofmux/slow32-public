#!/bin/bash
# run-stage08-fuzz.sh [N] [FIRST] -- random-program differential for the
# stage08 C compiler: N generated programs (default 2000) from seed FIRST
# (default 1) in each of three profiles -- wide (globals, pointers,
# structs, 64-bit, signed, floating point, while/do, goto), narrow (the
# scalar subset, where the shapes found first stay dense) and odd (wide,
# with the shapes of selfhost ISSUES-150, cfuzz.py's ODD) -- each
# built with clang and with selfhost/stage08/cc.s32x, outputs compared.
# Failures land in regression/results-fuzz/{wide,narrow,odd}/ as seed-N.c
# and seed-N.txt; `fuzz/cfuzz.py reduce N --profile P` shrinks one.  See
# fuzz/cfuzz.py for the generator, the host-compiler tie-break and the
# reducer.  Then as many of fuzz/pkfuzz.py's structures and unions under
# #pragma pack, their layout and bytes held to clang's (failures in
# results-fuzz/pack/).  KIT (default ~/s32x) supplies crt0, libc and
# headers.
set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
rc=0
for p in wide narrow odd; do
    python3 "$HERE/fuzz/cfuzz.py" run --profile $p -n "${1:-2000}" -s "${2:-1}" --keep "$HERE/results-fuzz/$p" || rc=1
done
python3 "$HERE/fuzz/pkfuzz.py" run -n "${1:-2000}" -s "${2:-1}" --keep "$HERE/results-fuzz/pack" || rc=1
exit $rc
