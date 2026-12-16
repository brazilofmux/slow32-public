# pascal — p7, ISO 7185 Pascal for SLOW-32

Status: **L1 (2026-11-29): p7 compiles itself and Pascal-P5, and all of
ISO 7185 level 1 -- level 0 and conformant array parameters.  The Pascal
Acceptance Test (Pascal-P5's iso7185pat.pas, 3,725 lines through every
feature of the standard) compiles, runs, and prints exactly what P5 itself
prints, line for line; every compile-time error of P5's rejection test
is refused, and 53 of its 76 run-time errors are caught.**  integer, real (double), boolean, char,
enumerations and subranges; arrays, packed arrays and strings, records with
variants, sets, pointers, files and text files with `input`, `output` and
program parameters bound to command-line arguments; every statement, `goto`
out of procedures included; procedures and functions nested to any depth,
with value, `var`, procedural and functional parameters, and value and
`var` conformant arrays of any number of dimensions; all the required
procedures and functions, `pack` and `unpack` among them.  Index, subrange,
nil, `case`, file and arithmetic errors are caught at run time.  `and` and
`or` short-circuit, as in Turbo Pascal.  It stops at the first error.  What
comes next is in `docs/plans/pascal.md`.

    ./build.sh                    # out/p7 (seeded by fpc -Miso) and out/p7rt.s32o
    ./selfhost.sh                 # out/p7.s32x: p7 built by p7, the fixed point
    ./compile.sh prog.pas prog.s32x
    tools/dbt/slow32-dbt prog.s32x
    tests/run-tests.sh            # every test; --update re-takes FPC's answers
    tests/run-driver.sh           # what compile.sh says to a bad command line
    tests/run-pat.sh              # the PAT against P5's own output (needs ~/refs)
    tests/run-prt.sh              # P5's 427 rejection tests, held to prt-verdicts.txt
    tests/run-p5.sh               # Pascal-P5 built by p7 runs the PAT (needs ~/refs)

## How it is built

p7 is written in ISO 7185 Pascal and kept to it (no FPC extensions), so any
ISO compiler can build it.  `build.sh` concatenates the parts in
`src/` (the order is in `src/head.pas`) into `out/p7.pas`, and the host's
Free Pascal in ISO mode builds that.  Until p7 compiles itself, FPC is the
seed: `selfhost.sh` has the FPC build compile p7, and that compiler (on
SLOW-32) compile p7 again, to the same bytes.  Then `out/p7.s32x` is p7
without FPC; `P7=out/p7.s32x` runs the harnesses with it.  The code
generator is the four files in `src/s32/`; a port replaces them.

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
by hand.  A `NAME.err` test must be refused with that message, and a
`NAME.seg` is a segment linked with `NAME.pas`.

Under `{$E+}` p7 also takes the extensions of the era's MVS Pascals:
`otherwise` in `case`, `external` and `fortran` routines, `reset(f,
name)` and `rewrite(f, name)`, `halt(n)`, and `segment` units (`compile.sh prog.pas prog.s32x unit.pas ...`).  Without it p7 is
strict ISO; the plan has the details.

p7 ends with the exit status 8 when it finds an error in the program,
0 when it finds none.

Turbo Pascal (`docs/plans/turbo.md`): `compile.sh --tp prog.pas`
compiles a program in Turbo mode.  It takes TP 5.5's language with its
units (Crt and Dos among them) and objects, BP 7's additions, and asm
blocks of SLOW-32 assembly.  The tests in `tests/tp` are held to Turbo
Pascal 5.5's own output, run under dos-monster (Crt's to its screen),
and those in `tests/tp7` to FPC -Mtp's.  `tests/run-tpdemos.sh`
compiles Borland's BREAKOUT demo from the TP 5.5 disks, with the four
statements of its SCREEN unit that drive the PC made comments, and plays
it.  The PC itself (Mem, Port, Intr, inline, interrupt handlers, real-
mode addresses, the Graph and Overlay units) is refused by name: p7
carries Pascal, not the PC.

References (never in git): Pascal-P5 at `~/refs/pascal-p5/p5`, with the
PAT, the PRT and P5's recorded output.  Clone it from
`https://git.code.sf.net/p/pascalp5/code`.
