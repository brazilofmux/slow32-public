#!/bin/bash
# Generate patches for SLOW32 integration into LLVM
# This script generates patches by comparing against upstream LLVM

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PATCHES_DIR="$(dirname "$SCRIPT_DIR")/patches"
LLVM_DIR="${LLVM_DIR:-$HOME/llvm-project}"

echo "Generating SLOW32 integration patches against upstream LLVM..."
echo "=============================================================="

# Ensure patches directory exists
mkdir -p "$PATCHES_DIR"

# Change to LLVM directory
cd "$LLVM_DIR"

# Find the upstream base commit automatically via merge-base.
# This ensures patches contain ONLY our SLOW-32 changes, not upstream diffs.
BASE=$(git merge-base HEAD origin/main)
if [ -z "$BASE" ]; then
    echo "Error: cannot find merge-base with origin/main"
    echo "Make sure 'git fetch origin' has been run."
    exit 1
fi
echo "Upstream base (merge-base HEAD origin/main): $(git log --oneline -1 $BASE)"
echo ""

# 1. Triple.h, Triple.cpp, TargetDataLayout.cpp (LLVM core architecture support;
#    since Sep 2026 upstream keeps every target's data-layout string in
#    Triple::computeDataLayout(), so the slow32 case lives there too),
#    and TargetLibraryInfo.cpp (the C library functions SLOW-32 lacks)
echo "1. Generating LLVM Triple patch..."
git diff $BASE HEAD -- \
    llvm/include/llvm/TargetParser/Triple.h \
    llvm/lib/TargetParser/Triple.cpp \
    llvm/lib/TargetParser/TargetDataLayout.cpp \
    llvm/lib/Analysis/TargetLibraryInfo.cpp \
    > "$PATCHES_DIR/01-llvm-triple.patch" 2>/dev/null || true

if [ -s "$PATCHES_DIR/01-llvm-triple.patch" ]; then
    lines=$(wc -l < "$PATCHES_DIR/01-llvm-triple.patch")
    echo "   Created: 01-llvm-triple.patch ($lines lines)"
else
    echo "   No changes in Triple files"
    echo "" > "$PATCHES_DIR/01-llvm-triple.patch"
fi

# 2. LLVM CMake files
echo "2. Generating LLVM CMake patch..."
git diff $BASE HEAD -- llvm/CMakeLists.txt llvm/lib/Target/CMakeLists.txt > "$PATCHES_DIR/02-llvm-cmake.patch" 2>/dev/null || true

if [ -s "$PATCHES_DIR/02-llvm-cmake.patch" ]; then
    lines=$(wc -l < "$PATCHES_DIR/02-llvm-cmake.patch")
    echo "   Created: 02-llvm-cmake.patch ($lines lines)"
else
    echo "   No changes in LLVM CMake files"
    echo "" > "$PATCHES_DIR/02-llvm-cmake.patch"
fi

# 3. Clang Targets.cpp
echo "3. Generating Clang targets patch..."
git diff $BASE HEAD -- clang/lib/Basic/Targets.cpp > "$PATCHES_DIR/03-clang-targets.patch" 2>/dev/null || true

if [ -s "$PATCHES_DIR/03-clang-targets.patch" ]; then
    lines=$(wc -l < "$PATCHES_DIR/03-clang-targets.patch")
    echo "   Created: 03-clang-targets.patch ($lines lines)"
else
    echo "   No changes in Clang Targets.cpp"
    echo "" > "$PATCHES_DIR/03-clang-targets.patch"
fi

# 4. Clang CMake files
echo "4. Generating Clang CMake patch..."
git diff $BASE HEAD -- clang/lib/Basic/CMakeLists.txt clang/lib/Basic/Targets/CMakeLists.txt > "$PATCHES_DIR/04-clang-cmake.patch" 2>/dev/null || true

if [ -s "$PATCHES_DIR/04-clang-cmake.patch" ]; then
    lines=$(wc -l < "$PATCHES_DIR/04-clang-cmake.patch")
    echo "   Created: 04-clang-cmake.patch ($lines lines)"
else
    echo "   No changes in Clang CMake files"
    echo "" > "$PATCHES_DIR/04-clang-cmake.patch"
fi

# 5. Clang driver toolchain (slow32asm/s32-ld integration, -mdebug-io)
echo "5. Generating Clang driver patch..."
git diff $BASE HEAD -- \
    clang/lib/Driver/ToolChains/SLOW32.h \
    clang/lib/Driver/ToolChains/SLOW32.cpp \
    clang/lib/Driver/ToolChains/CommonArgs.cpp \
    clang/lib/Driver/Driver.cpp \
    clang/lib/Driver/CMakeLists.txt \
    clang/include/clang/Options/Options.td \
    clang/test/Driver/slow32-toolchain.c \
    clang/test/Driver/Inputs/slow32_installed_tree \
    > "$PATCHES_DIR/05-clang-driver.patch" 2>/dev/null || true

if [ -s "$PATCHES_DIR/05-clang-driver.patch" ]; then
    lines=$(wc -l < "$PATCHES_DIR/05-clang-driver.patch")
    echo "   Created: 05-clang-driver.patch ($lines lines)"
else
    echo "   No changes in Clang driver files"
    echo "" > "$PATCHES_DIR/05-clang-driver.patch"
fi

# Summary
# 6. libc++ (the locale support header for the runtime's POSIX 2008
#    locales; std::filesystem's remove_all by path, there being no openat)
echo "6. Generating libc++ patch..."
git diff $BASE HEAD -- \
    libcxx/include/__locale_dir/support/slow32.h \
    libcxx/include/__locale_dir/locale_base_api.h \
    libcxx/include/CMakeLists.txt \
    libcxx/include/module.modulemap.in \
    libcxx/src/filesystem/operations.cpp \
    > "$PATCHES_DIR/06-libcxx.patch" 2>/dev/null || true
lines=$(wc -l < "$PATCHES_DIR/06-libcxx.patch")
echo "   Created: 06-libcxx.patch ($lines lines)"

echo "7. Generating flang patch..."
git diff $BASE HEAD -- flang flang-rt > "$PATCHES_DIR/07-flang.patch" 2>/dev/null || true
lines=$(wc -l < "$PATCHES_DIR/07-flang.patch")
echo "   Created: 07-flang.patch ($lines lines)"

echo ""
echo "Patch generation complete!"
echo "=========================="
echo "Generated patches in: $PATCHES_DIR"
echo ""
ls -lh "$PATCHES_DIR"/*.patch

# Show which files are modified by the patches
echo ""
echo "Files modified by patches:"
echo "--------------------------"
for patch in "$PATCHES_DIR"/*.patch; do
    if [ -s "$patch" ]; then
        echo "$(basename "$patch"):"
        grep "^+++" "$patch" 2>/dev/null | sed 's/^+++ b\//  /' || true
    fi
done

echo ""
echo "Testing patch compatibility with Docker build..."
echo "================================================"
echo ""
echo "Docker build uses 'main' branch (LLVM 22 development)"
echo "Patches are generated against the same branch for compatibility"
echo ""
echo "To manually test patches:"
echo "1. Clone fresh LLVM: git clone --depth 1 --branch main https://github.com/llvm/llvm-project.git /tmp/test-llvm"
echo "2. Apply patches: cd /tmp/test-llvm && for p in $PATCHES_DIR/*.patch; do patch -p1 < \$p; done"
echo "3. If patches fail, you may need to regenerate against release/19.x instead of main"
echo ""
echo "Note: The backup.sh script should also be run to ensure SLOW32 backend files are up to date"