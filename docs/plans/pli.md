# PL/I on SLOW-32 (and, after it, S/370)

Status: **planning (2026-12-01).**  Nothing built yet.  This file says
what the first goal is, where the compiler's parts come from, what
holds it to the right answers, and in what order it is built.

## Why this one

The mainframe languages the tree carries on both machines are COBOL
(cobol/, cobc370), Fortran (fortran/, fort370) and Pascal (pascal/,
pasc370).  PL/I is the one missing: IBM's own systems-and-business
language of the 360, the one that meant to replace the other two.
Unlike Pascal, PL/I is read for its numbers -- FIXED DECIMAL, record
I/O, conditions -- so it needs an optimizing back end, not p7's
straight-line generator.  The shape is fortran/ and fort370 (a C front
end on the HIR optimizer), with cobol/'s decimal arithmetic and a few
of p7's habits (hooks per target, the character set never assumed).

## The first goal: Subset G

ANSI X3.74-1987, the General-Purpose Subset, ISO/IEC 6522:1992 since.
It is the PL/I that was meant to be implemented: the full language
(X3.53-1976) without its heaviest corners -- as the DR manual
describes it, no multitasking, no CONTROLLED, no AREA or OFFSET, no DATA-directed I/O, no compile-time
procedures, a smaller set of conversions -- and with the parts real
programs use: FIXED BINARY and DECIMAL, FLOAT, CHARACTER and BIT
strings (VARYING), PICTURE, arrays with asterisk extents, structures,
BASED and pointers, recursion, internal procedures, ENTRY and LABEL
values, ON-units, stream and record I/O, `%INCLUDE` and `%REPLACE`.

Full PL/I is not ruled out; it is not the first goal.  What Subset G
leaves out is refused by name, as f77 refuses what it does not take.

## The texts

Held in `~/refs/pli` (not in git):

- **Digital Research, PL/I Language Reference Manual (1982)** -- a
  reference manual for a Subset G compiler (PL/I-80/86).  Appendix D
  lists the five ways it falls short of G (no DEFINED, FLOAT DECIMAL,
  PICTURE as data, asterisk extents; five built-ins) and what it adds
  (ASCII, RANK).  With that appendix read backwards it is the nearest
  free description of G itself.  Also its PL/I-80 Language Manual (1980).
- **IBM PL/I (F) Language Reference, GC28-8201-4 (1972)** and the
  **PL/I (F) Programmer's Guide, GC28-6594-7 (1971)** -- the full
  language as the oracle on TK5 implements it, and its run-time
  messages and options.

Not held: the standard itself.  X3.74-1987 and ISO/IEC 6522:1992 are
for sale (ANSI, BSI), not free.  **Open question for the user: is it
worth buying, as the COBOL editions were collected?**  Until then the
DR manual plus IBM's is the authority, and where they disagree the
plan records which was followed.

## Oracles

1. **IBM PL/I (F) on TK5.**  The catalogued procedures (PL1LFC,
   PL1LFCLG, ...), SYS1.PL1LIB and a sample (PRIMPL1) are there; the
   first job of P0 proves the compiler runs.  It is full 1960s PL/I, a
   superset of G in most places and older in some (48-character set,
   7-character external names, its own conversion rules); a difference
   from it is a question, not a verdict -- the policy xbase has with
   FoxPro.  Its FLOAT is hexadecimal, so float results are compared to
   it only through formats that round away the last digits.
2. **Iron Spring PL/I** (free, closed-source, Linux i386, run time
   LGPL) -- "most of Subset G" and much of the full language.  An
   untrusted binary: run in a container only.  The fast oracle, for
   fuzzing.
3. **Digital Research PL/I-80** under ~/z80's CP/M -- the only Subset G
   compiler of the three, if the distribution disks can be found.
   Optional.

## Corpus

To collect into `~/refs/pli`: Rosetta Code's PL/I solutions; the
PL/I (F) samples on TK5 and the CBT tape; textbook programs (the DR
bibliography: Augenstein and Tenenbaum, Conway, Hughes); PL/I programs
from the mainframe preservation sites.  No NIST suite is known to
exist for PL/I; P0 looks.  A test suite of our own grows as for f77:
one test per feature, checked against an oracle when written.

## Where the parts come from

- **Front end:** new, in C, one translation unit as f77.c is, lexer in
  ragel.  Built by the host compiler; written so that cc370 compiles it
  for MVS (fort370's constraints: C89, an arena, tables that grow, no
  1 MB arrays on the stack).
- **Optimizer and SLOW-32 back end:** the HIR -- **not a fifth copy.**
  The tree carries several already (fortran/src, cobol/src/hir,
  sbc's, stage08's and the cross compilers').  pli/ builds against fortran/src's headers by include
  path; what PL/I needs from the HIR is added there, where f77 gets it
  too and the Fortran gates check it.
- **S/370 back end:** fort370/backend, the same way, when pli370
  starts.  One thing it lacks: fort370 keeps a program unit's storage
  static, as FORTRAN H does; PL/I has recursion and AUTOMATIC storage
  in every block, so pli370 needs the save-area chain with dynamic
  storage that PL/I (F) itself uses.  That is the largest back-end
  difference and is designed in P8, not discovered there.
- **Run time:** C, in two halves as f77's is -- conversions, stream
  I/O, PICTURE, the condition machinery and FIXED DECIMAL arithmetic.
  Decimal follows cobol/'s run time (packed, exact, software on
  SLOW-32); on S/370 it is the decimal instructions (AP, SP, MP, DP,
  ZAP, CP, ED) emitted in line.

## Design rules from the first day

- **The character set is the target's.**  EBCDIC collates digits
  after letters; comparisons, COLLATE, TRANSLATE and PICTURE go through
  the target's tables, never through ASCII arithmetic (p7's gcharof
  rule).
- **FLOAT is the target's.**  IEEE on SLOW-32, hexadecimal on S/370;
  a test prints floats only through formats both get the same, or
  carries an expected file per target.
- **Conditions are checked, not trapped, on SLOW-32.**  The machine
  raises nothing: DIV by zero gives all ones.  ZERODIVIDE,
  FIXEDOVERFLOW, SIZE, SUBSCRIPTRANGE and STRINGRANGE are tests the
  compiler emits where the condition is enabled; on S/370 the
  arithmetic ones come from program interruptions through SPIE, as
  PL/I (F) does it.
- **External names** are held to what the S/370 linkage editor takes
  (8 characters, upper case) or mapped, decided in P1, not later.
- **No PC-isms and no MVS-isms in the language.**  The language is
  ported; neither machine is emulated on the other.  ENVIRONMENT
  options are per target and documented.

## Milestones

**P0 -- collect.**  PL/I (F) compiles, links and runs a program on TK5
from mvsops; Iron Spring runs in a container; PL/I-80 if the disks
turn up.  The corpus gathered.  A feature list of Subset G (from DR
plus Appendix D, checked against IBM) written into this file as the
checklist the later milestones tick.

**P1 -- skeleton.**  pli/ with build.sh and compile.sh; lexer, blocks
(PROCEDURE, BEGIN, END), DECLARE of FIXED BINARY and CHARACTER,
assignment, DO (all forms), IF, CALL, RETURN, GO TO, PUT LIST and SKIP.
Lowered to HIR, linked, run.  Factorial, primes (TK5's PRIMPL1),
hello.  The test harness, with PL/I (F)'s output recorded beside each
test.

**P2 -- data.**  FIXED DECIMAL (p,q), FLOAT BINARY and DECIMAL, BIT,
VARYING; the precision rules of PL/I arithmetic (the result
precision of every operator) and the conversions between every pair
of types -- the part of PL/I that is hardest to get exactly right and
the one the oracles check best.  Arrays and structures (BY NAME
assignment is not in the DR manual; P0 settles whether G has it).  The arithmetic and string built-ins.

**P3 -- storage and procedures.**  AUTOMATIC, STATIC, BASED, pointers,
ALLOCATE and FREE, DEFINED, INITIAL, asterisk extents; recursion,
internal procedures and up-level references, ENTRY and LABEL
variables, non-local GO TO, RETURNS, parameter dummies (PL/I passes by
reference, and makes a copy when the types differ -- a classic source
of surprises, held to the oracles).

**P4 -- conditions.**  ON, SIGNAL, REVERT, condition prefixes, ONCODE
and the condition built-ins, the default actions and their messages
(PL/I (F)'s IHE text, as nearly as is useful), ERROR and FINISH.

**P5 -- stream I/O.**  GET and PUT, LIST and EDIT, every format item
including PICTURE and remote formats, PAGE, LINE, SKIP, ENDPAGE,
PAGESIZE and LINESIZE, files declared and opened.

**P6 -- record I/O and the preprocessor.**  READ, WRITE, REWRITE,
DELETE, KEYED and SEQUENTIAL and DIRECT access, ENDFILE and KEY;
`%INCLUDE` and `%REPLACE`.

**P7 -- the gates.**  The oracle differential over the corpus with a
verdict file (`swag.py`'s shape); a random program generator held to
Iron Spring (`ffuzz.py`'s shape, without undefined behaviour --
PL/I has less of it than C, its conversions being defined); memcheck
and the LLVM-free HIR paths under the existing sanitizer gate.

**P8 -- pli370.**  The repository beside fort370 and cobc370, the
front end and run time shared as fort370 shares f77's, the back end
from fort370's with the dynamic save-area chain and in-line decimal.
The PL/I (F) comparison then on the same machine as the oracle,
timings included, as fort370 is measured against FORTRAN H.

## Names

- `pli/` in the tree; the compiler `pli`, the driver `s32pli
  prog.pli -o prog.s32x` (s32f77's shape).  A container image only
  when there is something to ship.
- **pli370** for the S/370 side, beside fort370, cobc370 and pasc370.
  The name says PL/I, not Subset G, so it stays right if it grows.

## Open questions

- Buy the standard (X3.74 or ISO/IEC 6522)?
- SLOW-32 first through P7, then pli370 (the recommendation, as
  fortran/ led fort370) -- or pli370 started at P3, when the storage
  model is fixed and before the run time hardens around one machine?
