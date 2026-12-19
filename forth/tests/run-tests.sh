#!/bin/bash
# Forth Kernel Regression Tests
# Pipes prelude + test through emulator, compares output against expected.

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
FORTH_DIR="$(dirname "$SCRIPT_DIR")"
ROOT_DIR="$(dirname "$FORTH_DIR")"
# Tree paths by default; EMU / S32_FORTH_KERNEL / S32_FORTH_PRELUDE point at
# an installed copy (the slow32:forth image: /opt/slow32/forth).
EMULATOR="${EMU:-$ROOT_DIR/tools/emulator/slow32}"
KERNEL="${S32_FORTH_KERNEL:-$FORTH_DIR/kernel.s32x}"
PRELUDE="${S32_FORTH_PRELUDE:-$FORTH_DIR/prelude.fth}"

RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m'

TOTAL=0
PASSED=0
FAILED=0

# Strip emulator chrome and Forth prompts, leaving only test output
filter_output() {
    sed 's/ok> //g' | \
    grep -v '^Starting execution$' | \
    grep -v '^SLOW-32 Forth$' | \
    grep -v '^HALT ' | \
    grep -v '^Program halted' | \
    grep -v '^Instructions executed' | \
    grep -v '^Cycles' | \
    grep -v '^Wall time' | \
    grep -v '^Performance' | \
    sed 's/[[:space:]]*$//' | \
    grep -v '^$'
}

echo "Forth Kernel Regression Tests"
echo "============================="
echo ""

for test_file in "$SCRIPT_DIR"/test-*.fth; do
    [ -f "$test_file" ] || continue
    test_name=$(basename "$test_file" .fth)
    expected="$SCRIPT_DIR/expected/${test_name}.expected"

    if [ ! -f "$expected" ]; then
        printf "%-30s ${RED}SKIP${NC} (no expected file)\n" "$test_name:"
        continue
    fi

    TOTAL=$((TOTAL + 1))

    # From the tests' own directory: the files a test names are there
    actual=$(cd "$SCRIPT_DIR" && cat "$PRELUDE" "$test_file" | timeout 10 "$EMULATOR" "$KERNEL" 2>/dev/null | filter_output || true)
    expected_content=$(cat "$expected")

    if [ "$actual" = "$expected_content" ]; then
        printf "%-30s ${GREEN}PASS${NC}\n" "$test_name:"
        PASSED=$((PASSED + 1))
    else
        printf "%-30s ${RED}FAIL${NC}\n" "$test_name:"
        FAILED=$((FAILED + 1))
        diff --color=auto <(echo "$actual") <(echo "$expected_content") | head -20
        echo ""
    fi
done

# The exit status, which the files above cannot show: 0 for a clean run,
# 1 when an uncaught error reached QUIT off a terminal, though input went on.
status_case() {   # name, input, the status it must give
    TOTAL=$((TOTAL + 1))
    local rc=0
    (cd "$SCRIPT_DIR" && printf '%s' "$2" | S32_STDIN_PREFIX="$PRELUDE" timeout 10 "$EMULATOR" "$KERNEL" >/dev/null 2>&1) || rc=$?
    if [ "$rc" = "$3" ]; then
        printf "%-30s ${GREEN}PASS${NC}\n" "$1:"
        PASSED=$((PASSED + 1))
    else
        printf "%-30s ${RED}FAIL${NC} (exit status %s, not %s)\n" "$1:" "$rc" "$3"
        FAILED=$((FAILED + 1))
    fi
}
status_case status-clean $'1 2 + .\n' 0
status_case status-bye $'1 2 + . BYE\n' 0
status_case status-error $'NOSUCH\n1 2 + .\n' 1
status_case status-error-bye $'1 0 /\nBYE\n' 1
status_case status-caught $'1 0 \' / CATCH .\n' 0
# BYE, and the end of the input, write the blocks UPDATE marked; a block
# that cannot be written makes the status 1
status_case blocks-bye-saves $'S" status-blocks.tmp" OPEN-BLOCKS S" saved" 2 BUFFER SWAP MOVE UPDATE BYE\n' 0
status_case blocks-were-saved $'S" status-blocks.tmp" OPEN-BLOCKS 2 BLOCK 5 S" saved" COMPARE S" status-blocks.tmp" DELETE-FILE DROP : CHECK 0= IF BYE THEN ; CHECK NOSUCH\n' 0
status_case blocks-save-fails $'S" no-such-dir/x.tmp" OPEN-BLOCKS 1 BUFFER DROP UPDATE\n' 1
# the data stack holds 2,048 cells for a program, and 32 more for the
# interpreter; a push past them is stopped by the engine (the stack
# begins the data region), before it writes anything
status_case stack-full-fits $': P 0 ?DO I LOOP ; 2048 P\n: CHECK DEPTH 2048 <> IF 1 0 / THEN ; CHECK\n' 0
status_case stack-overflow-stops $': P 0 ?DO I LOOP ; 2081 P\n' 139
# and the return stack 2,048 for a program: as deep a recursion leaves
# the data stack under it as it was
# C" holds 255 characters: a longer one is -18, where its count wrapped
status_case cquote-too-long ": CL C\" $(printf 'y%.0s' $(seq 300))\" ;"$'\n' 1
status_case cquote-longest ": CL C\" $(printf 'y%.0s' $(seq 255))\" ;"$'\n' 0
status_case rstack-full-fits $'111 : D DUP IF 1- RECURSE THEN ; 2048 D DROP\n: CHECK 111 <> IF 1 0 / THEN ; CHECK\n' 0

echo ""
echo "============================="
echo "Results: $PASSED/$TOTAL passed, $FAILED failed"
if [ $FAILED -eq 0 ]; then
    echo -e "${GREEN}All tests passed!${NC}"
else
    echo -e "${RED}Some tests failed.${NC}"
    exit 1
fi
