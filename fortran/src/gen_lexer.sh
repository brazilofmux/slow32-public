#!/usr/bin/env bash
set -euo pipefail
# Generate the Ragel -G2 Fortran token scanner.
# ragel runs here with relative names, so the output's #line directives
# name the .rl relatively, not by a path on one machine.
cd "$(dirname "$0")"
ragel -G2 -o f77_lexer_gen.c f77_lexer.rl
echo "Generated: $(wc -l < f77_lexer_gen.c) lines"
