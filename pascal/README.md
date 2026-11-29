# pascal — p7, ISO 7185 Pascal for SLOW-32

Status: **M1 (2026-11-29).**  p7 compiles integer, boolean and char
programs: constants, type and variable declarations, labels; `if`, `while`,
`repeat`, `for` (both ways), `case`, `goto` within a block, compound
statements; procedures and functions, nested to any depth, recursive and
`forward`, with value and `var` parameters, any number of them; `write` and
`writeln` to `output` with field widths; `abs`, `sqr`, `odd`, `ord`, `chr`,
`succ`, `pred`.  It stops at the first error, as Turbo Pascal does.  What
comes next is in `docs/plans/pascal.md`.

    ./build.sh                    # out/p7 (seeded by fpc -Miso) and out/p7rt.s32o
    ./compile.sh prog.pas prog.s32x
    tools/dbt/slow32-dbt prog.s32x
    tests/run-tests.sh            # every test; --update re-takes FPC's answers

## How it is built

p7 is written in ISO 7185 Pascal and kept to it (no FPC extensions), so any
ISO compiler can build it.  `build.sh` concatenates the parts in
`src/` (the order is in `src/head.pas`) into `out/p7.pas`, and the host's
Free Pascal in ISO mode builds that.  Until p7 compiles itself, FPC is the
seed.  The code generator is the four files in `src/s32/`; a port replaces
them.

One pass, Wirth style: the parser calls the generator with operands
("items") as it goes, and SLOW-32 assembly comes out.  Expressions use
r11–r28 as a stack, frames are reached through static links, and the
run-time library (`runtime/p7rt.c`, its interface in its header comment)
is C for now.

## Tests

`tests/run-tests.sh` compiles each `tests/*/NAME.pas`, runs it on the DBT,
and holds its output and exit status to `NAME.exp`.  `--update` takes the
expected output from FPC's build of the same program.  Where FPC is wrong
(see the plan), the source says "hand-checked" and `NAME.exp` was checked
by hand.  A `NAME.err` test must be refused with that message.

References (never in git): Pascal-P5 at `~/refs/pascal-p5/p5`, with the
PAT, the PRT and P5's recorded output.  Clone it from
`https://git.code.sf.net/p/pascalp5/code`.
