# SWAG: Turbo mode on real programs

Status: **S0 done (2026-11-30): TP 5.5 takes 1,029 parts, p7 418.  S1 next.**

## What and why

T0 to T8 (`docs/plans/turbo.md`) built Turbo mode against probes written
for it and one Borland demo.  This plan holds it to code that people
wrote in the period: SWAG, the SourceWare Archive Group's collection of
Turbo Pascal programs, units and answers from the BBS and FidoNet years.
It was last released on 1997-11-29 and has 4,188 files in 57
categories.  The COBOL and Fortran fronts grew solid this way, against
NIST's suites and gfortran's corpus.  This one has an oracle for
every program: Turbo Pascal 5.5 itself, run under dos-monster.

The corpus is the copy at github.com/nickelsworth/swag (BSD unless a
file says otherwise).  It is kept in `~/refs/swag` and is not in git, as
the P5 and Borland sources are not.  The tools and the recorded verdicts
are in git under `pascal/tests/swag/`.

## The corpus, measured (2026-11-30)

`swag.py split` cuts each file into its programs and units.  A SWAG
file is often a message: a unit, then a program using it, then another
answer, and TP stops at the first `end.`.  Each unit is written under
its own name beside the programs, so both compilers find it, and the
cut gives 3,430 parts.

- TP 5.5 takes 1,029 of them: programs, and units that compile.  The
  rest are fragments, code for TP 6 and 7 (`$G+`, `asm`, Objects,
  Strings), Delphi and Windows, or lines past TP's 127 columns.
- 426 of the 1,029 use the real-mode PC: `Intr`/`MsDos` (245), `Mem`/
  `Port` (170), `Seg`/`Ofs`/`Ptr` (151), `inline` (85), `absolute
  $B800:0` (67), `interrupt` procedures (44).  `turbo.md` put these out
  of scope, and they stay there; S2 makes p7 refuse them by name.
- That leaves 603 parts in scope, 430 of them programs.  p7 compiles
  229 of the 603.

p7's commonest refusals on the in-scope parts, with their causes:

| Refusal | Cause |
|---|---|
| unresolved `main` (135) | a unit compiled alone is linked as a program: the harness's fault |
| `^H`, `^Z`, `^C` (25+) | Turbo's control-character constants are not scanned |
| `"0".."9":` in case (17) | case labels with ranges (TP's `a..b:`) |
| `#27+'['`, `t+t`, `[' '..'}']` (16) | constant expressions: strings, sets and reals |
| `SearchRec`, `FindFirst` (45) | the Dos unit's directory search |
| `double`, `extended`, `single` (14) | TP's 8087 types |
| `F[0] := c` (7) | a function's string result indexed on the left |
| `Word(H)` as a var argument, `T(A)[j]` (6) | variable casts in every variable position |
| `(* p} *)` | a `}` inside `(* *)` closes the comment; in TP it does not |
| control variable not local (12), threatened (6), result unassigned (3) | ISO rules TP does not have |
| `SetTextBuf`, `FileMode`, `ExitProc`, `GetFAttr`, `FSearch`, `FExpand`, `DiskSize`, `ChDir`, `GetFTime`, `Printer` | System, Dos and Printer pieces not written yet |
| labels past 9999, identifiers as labels | TP's labels |

## Milestones

- **S0, the harness.**
  - `pascal/tests/swag/swag.py`: `split`, then `tp` and `p7` (each
    compiles every part), then `report` (p7's refusals on what TP
    takes, grouped).  8 jobs; TP's sweep takes 25 s, p7's 30 s.
  - A unit compiled alone stops at its object (`compile.sh -c`).
  - The verdicts are recorded in `pascal/tests/swag/verdicts.txt`, one
    line a part: file names and verdicts only, no SWAG text.  `swag.py
    check` fails when a part that agreed stops agreeing, and names those
    that got better (`--update` records them).  This is the gfortran
    corpus gate's shape.
  - Each refusal is classed: `x86` for the real-mode PC (S2), `gap`
    for what p7 should take, `p7bug`.
  - p7 now names the undeclared identifier ("identifier not declared:
    seg"), which the classing needs and users want.

  **Done (2026-11-30).**  The first recorded verdicts:
  - TP takes 1,029 parts, and p7 418 of them.
  - 340 are refused for the real-mode PC and 271 are gaps.
  - The 135 "unresolved main" cases were the harness's: units now stop
    at their object.
  - p7 takes 62 parts that TP 5.5 refuses.  All of them are expected:
    lines past TP's 127 columns, TP 6/7 directives, and BP 7's
    additions (`const` parameters, `break`, a function called as a
    statement), which Turbo mode includes since T8.  They are recorded
    as `extra`.  A new `extra` is printed, so a lenient p7 is noticed.

- **S1, compile what TP compiles.**  The table above, in order of how
  many parts each item unblocks.  Each item is a test in `tests/tp`,
  held to TP as T0 to T8 were, before it counts.  Library pieces with no
  SLOW-32 meaning (`SwapVectors`, `Exec`) do what TP does when they
  fail, and say so in `turbo.md`.

- **S2, refuse the PC by name.**  `inline`, `interrupt`, `Mem`/`Port`,
  `Seg`/`Ofs`/`Ptr`, `absolute seg:ofs`, and `Intr`/`MsDos` beyond the
  cursor calls Dos has: "real-mode PC: not supported", not a confusing
  syntax error.  The verdict file counts them apart.

- **S3, run what both compile.**  Each program that both compilers take
  and that needs no input is run under TP (dos-monster, with a time
  limit) and under p7.  Programs that use Crt are compared by screen,
  as `tests/tp` does.  A difference is a question, not a verdict: TP's
  6-byte real and decimal ties are known (`turbo.md`), and programs
  that read the clock or the environment differ legitimately.  Each one
  is classed and recorded beside the compile verdicts.  This is where
  wrong code shows up.

- **S4, TP 6 and 7.**  Parts TP 5.5 refuses for `asm`, `$G+` and BP 7's
  syntax are tried with FPC `-Mtp` as their oracle, as `tests/tp7` is.
  This milestone is smaller and comes later.

Not planned: the `$B800` text screen as memory, mapped onto the
terminal.  SWAG writes to it everywhere, and it would be fun.  It is
the PC, though, and S2 refuses it.  It can be reopened as a separate
question.

## Gates

All of T0 to T8's gates, every milestone: the ISO identity check (an
intended message change is checked by reading the difference), selfhost,
`run-tests` with both compilers, PRT, PAT, P5, `run-tpdemos`, and
memcheck.  From S0 on, `swag.py check` is a gate too, after any change
to p7's front end, the generator or the run-time.
