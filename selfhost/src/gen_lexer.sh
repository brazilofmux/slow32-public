#!/usr/bin/env bash
set -euo pipefail

# Generate Ragel -G2 lexer.
# No post-processing needed -- stage03 s32-cc handles:
#   - #line directives (pp_dir skips unknown directives)
#   - Prefix ++/-- (p_unary TK_INC/TK_DEC)
#   - Duff's device pattern (nested switch fix)
#   - const qualifier (p_btype skips it)

# ragel runs here with relative names, so the output's #line directives
# name the .rl relatively, not by a path on one machine.
cd "$(dirname "$0")"

ragel -G2 -o c_lexer_gen.c c_lexer.rl

echo "Generated: $(wc -l < c_lexer_gen.c) lines, $(wc -c < c_lexer_gen.c) bytes"
