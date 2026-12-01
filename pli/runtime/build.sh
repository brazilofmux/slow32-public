#!/bin/bash
# Build the PL/I run time for SLOW-32: libpli.c -> libpli.s32o.
#
# pli/ is in the tree's ordinary universe, as fortran/ is: the host
# SLOW-32 toolchain (LLVM) builds guest code.
set -eu
HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "$HERE/../.." && pwd)"
LLVM_BIN="${LLVM_BIN:-$HOME/llvm-project/build/bin}"
OPT="${OPT:--O2}"
S32_AS="${S32_AS:-$ROOT/tools/assembler/slow32asm}"
S32_RT_INCLUDE="${S32_RT_INCLUDE:-$ROOT/runtime/include}"

"$LLVM_BIN/clang" -target slow32-unknown-none -S -emit-llvm $OPT \
    -nostdinc -fno-builtin -I"$S32_RT_INCLUDE" \
    "$HERE/libpli.c" -o "$HERE/libpli.ll"
"$LLVM_BIN/llc" -mtriple=slow32-unknown-none "$HERE/libpli.ll" -o "$HERE/libpli.s"
"$S32_AS" "$HERE/libpli.s" "$HERE/libpli.s32o" >/dev/null
echo "built: $HERE/libpli.s32o"
