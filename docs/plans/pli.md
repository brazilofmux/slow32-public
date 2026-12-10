# PL/I on SLOW-32 (and, after it, S/370)

Status: **P6 done (2026-12-01): record I/O (READ, WRITE, REWRITE,
DELETE; SEQUENTIAL and DIRECT, KEYED) and %INCLUDE, with %REPLACE
taken as an extension (the user's decision); P5 (stream I/O), P4
(conditions) and P3 (storage and procedures) before it, held to PL/I
(F) and Iron Spring where they take the programs; P7 (the gates:
corpus, pfuzz, sanitizer, memcheck) done 2026-12-02.**  P8, pli370,
under way in its repository; P9, the IBM programs of the CBT tape
(the preprocessor first), next here.  pli370 began at P3, beside fort370, and runs every SLOW-32
test on MVS to its oracle's answer.  This file says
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
(X3.53-1976) without its heaviest corners -- no multitasking, no
CONTROLLED, no DATA-directed I/O, no COMPLEX, no compile-time
procedures, no DEFAULT or ENTRY statements, no BY NAME, implicit
conversion only where it is likely meant, and every name declared --
and with the parts real programs use: FIXED BINARY and DECIMAL, FLOAT,
CHARACTER and BIT strings (VARYING), PICTURE, arrays with asterisk
extents, structures and unions, BASED and pointers, AREA and OFFSET,
recursion, internal procedures, ENTRY and LABEL values, ON-units,
stream and record I/O, `%INCLUDE`.  The 1987 revision added to the
1981 subset (its Appendices A and B): SELECT, LEAVE, DO LOOP, UNTIL,
packages with EXPORTS, DEFINE CONSTANT, the short-circuit operators,
exclusive-or, UNION, the L format, and the enquiries (`MAXVAL(: ... :)`
and the rest).  The DR manual describes 1981's G, so none of those are
in it.

Full PL/I is not ruled out; it is not the first goal.  What Subset G
leaves out is refused by name, as f77 refuses what it does not take.

## The texts

Held in `~/refs/pli` (not in git):

- **ANSI X3.74-1987 (INCITS 74-1987 R1998)**, bought from the ANSI
  store, in `std/` with its text.  **The authority.**  Licensed to one
  user: it never enters git, and this tree cites it by section number
  (as "G 2.4.8", "G App. D") rather than quoting it.  The concrete
  syntax is chapter 2 (rules CH1-CH200 and CL1-), the semantics the
  rest, built-ins 9.5.4, conversions 9.6; Appendix D lists what G
  leaves out of X3.53-1976, A and B what it added, and 1.5.2 the
  forty-eight things an implementation defines and must document.
- **Digital Research, PL/I Language Reference Manual (1982)** -- a
  reference manual for a Subset G compiler (PL/I-80/86).  Appendix D
  lists the five ways it falls short of G (no DEFINED, FLOAT DECIMAL,
  PICTURE as data, asterisk extents; five built-ins) and what it adds
  (ASCII, RANK).  With that appendix read backwards it is the nearest
  free description of G itself -- of 1981's G, before the 1987
  additions.  Also its PL/I-80 Language Manual (1980).
- **IBM PL/I (F) Language Reference, GC28-8201-4 (1972)** and the
  **PL/I (F) Programmer's Guide, GC28-6594-7 (1971)** -- the full
  language as the oracle on TK5 implements it, and its run-time
  messages and options.
- **IBM OS PL/I Checkout and Optimizing Compilers: Language
  Reference, GC33-0009-3 (1974)**, from bitsavers -- the dialect of
  the CBT tape's programs (P9): the preprocessor as the Optimizer has
  it, DEFAULT.
- **IBM PL/I for MVS & VM Language Reference, SC26-3114-01 (1995)**
  -- the classic IBM language complete, the Optimizer's successor.
- **IBM Enterprise PL/I for z/OS V3R3: Language Reference,
  SC27-1460-03, and Messages and Codes, SC27-1461-03 (2004)** -- the
  modern language: UNION, ORDINAL, DEFINE ALIAS/STRUCTURE/ORDINAL and
  HANDLE, SIGNED/UNSIGNED, compound assignment, VALUE, WIDECHAR,
  LIMITED, none of them in the 1995 book.  The messages say what IBM
  holds an error, a warning, or nothing.
- **IBM PL/I for Windows Programming Guide, SC18-9977-00 (RDz 7.1,
  2007)** -- IBM's own PL/I on an ASCII, IEEE, little-endian machine
  with files and standard streams, SLOW-32's position: DEFAULT(ASCII
  IEEE NATIVE), workstation record types (`TYPE(LF)`, `CRLF`,
  `FIXED`, `VARLS`, `LLZZ`, ...), `DD:ddname` environment variables,
  SYSIN on stdin and SYSPRINT on stdout.

**The order of authority (the user's ruling, 2026-12-04): the
standard first, then IBM, with an exception for SLOW-32 only where
IBM's rule makes no sense there.**  Where a manual and the standard
disagree, the standard wins and the difference is a note in the test,
as cobol/ holds the NIST text over GnuCOBOL.  Where the standard says
nothing -- beyond G, or what it leaves to the implementation (1.5.2)
-- IBM decides: the mainframe books for the language, the Windows
guide for how a workstation sees files and streams.  An exception is
written down in pli/docs/impl.md with its reason; none is taken
silently.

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
  FIXEDOVERFLOW and SIZE are tests the compiler emits where the
  condition is enabled; on S/370 the arithmetic ones come from program
  interruptions through SPIE, as PL/I (F) does it.  (SUBSCRIPTRANGE
  and STRINGRANGE are not G's -- App. D.2.3 -- so they come with full
  PL/I, if it comes.)
- **External names** are held to what the S/370 linkage editor takes
  (8 characters, upper case) or mapped, decided in P1, not later.
  Decided: mapped (P7, 2026-12-01) -- pli370 hashes a longer one.  G
  makes the mapping the implementation's (1.5.2 item 3) and gives the
  program `EXTERNAL('name')` to choose its own; identifiers inside the
  program are at least 31 characters (1.5.1.2).
- **Document the implementation-defined list.**  G 1.5.2's 48 items
  (default precisions, the case of identifiers, ONCODE values, LINESIZE
  and PAGESIZE, the TIME string, ...) get one file, `pli/docs/impl.md`,
  each answered per target as it is decided.
- **No PC-isms and no MVS-isms in the language.**  The language is
  ported; neither machine is emulated on the other.  ENVIRONMENT
  options are per target and documented.

## Milestones

**P0 -- collect.  DONE 2026-12-01.**  All three oracles compile, link
and run a program, each from one command (`pli/tools`, whose README
says what each needs):

- `plfrun` -- PL/I (F) on TK5, the deck written out rather than taken
  from PL1LFCLG so marker steps can bracket GO's output.  IEMAA is
  there and works; ZERODIVIDE comes out as `IHE330I ZERODIVIDE AT
  OFFSET +00056 FROM ENTRY POINT X`, GO's RC 2000.
- `isrun` -- Iron Spring 1.4.1 (Apr 2026), an i386 static ELF, in an
  amd64 Debian image with binutils, no network.  Its run time is
  LGPL PL/I source: 98 files, 27,000 lines, a corpus in itself.
- `p80run` -- PL/I-80 1.4 (cpm.retropc.se) on ~/z80's real CP/M 2.2,
  keys from a script, the console caught on LST: through ^P.  16-bit:
  FIXED BINARY(31) is `NOT IMP` there, so tests for it stay within
  BIN(15) or leave it out.

On one program all three print the same values; they differ in layout
(blank lines before the first PUT SKIP, PUT LIST's tab stops).  The
corpus is in ~/refs/pli: Rosetta Code (`rosetta/`, 508 programs
from 463 tasks, 15,300 lines), PL/I-80's
44 sample programs, Iron Spring's 20 samples and its run time, TK5's
PRIMPL1.

**The Subset G checklist.**  First drawn from the DR manual; settled
the same day against the standard (section numbers are G's).  Every
earlier *(settle)* mark is answered below.

- *Program structure (2.4.1-2.4.5, 2.4.12-13):* a translation unit is
  one PACKAGE or one PROCEDURE.  Packages hold declarations (STATIC,
  BASED, constants -- no AUTOMATIC) and procedures, export by
  `EXPORTS(name, ...)` or `EXPORTS(*)`.  Internal PROCEDUREs and BEGIN
  blocks; OPTIONS (its content implementation-defined: MAIN is ours to
  define), RECURSIVE/NONRECURSIVE, RETURNS with one descriptor
  (`CHARACTER(*)` and `BIT(*)` allowed), EXTERNAL('name').  Parameters
  by reference with dummies for mismatched arguments; ENTRY
  declarations with descriptors, which G requires (App. D.5.2).
  **Every name is declared** (D.5.2; only SYSIN and SYSPRINT are
  contextual): no implicit declaration, no I-N rule, no DEFAULT.  One
  label per statement, none on DECLARE; condition prefixes only on
  PACKAGE, PROCEDURE and BEGIN; END closes one group and its label must
  match (D.1.1).  No ENTRY statement.  `%INCLUDE` only (2.5.6); its
  text-name is ours to define.
- *Statements (CH6):* assignment (one target -- D.3.1; arrays and
  structures only as D.7.2 items 11-12 allow; pseudo-variables
  EXPONENT, ONSOURCE, PAGENO, STRING, SUBSTR, UNSPEC, only as targets
  -- all six since cfdc90ed; written with arguments, BUILTIN by context), ALLOCATE (SET and IN
  optional, several at once), BEGIN, CALL, CLOSE, DECLARE, DEFINE
  CONSTANT, DELETE, DO, END, FORMAT, FREE, GET, GO TO, IF, LEAVE
  (optionally naming the group), null, ON (with SNAP, or SYSTEM), OPEN,
  PUT, READ, RETURN, REVERT, REWRITE, SELECT, SIGNAL, STOP, WRITE.
  **ITERATE is not G** (it is not in CH6); nor is LOCATE.
- *DO (CH65-73):* `DO;`, `DO LOOP;`, `DO WHILE(e) UNTIL(e);` (either or
  both), `DO v = e TO e BY e WHILE UNTIL`, `DO v = e REPEAT e WHILE
  UNTIL` -- one spec, no commalist (D.2.1); the control variable
  arithmetic, pictured or pointer.  IF, WHILE and UNTIL want BIT(1)
  (D.2.2).
- *SELECT (CH11-15):* `SELECT;` or `SELECT(e);`, `WHEN(e, ...)` and
  `WHEN ANY(...)` / `WHEN ALL(...)`, OTHERWISE.
- *Expressions (CH154-178):* the usual nine levels, with `&:` and `|:`
  (short-circuit), binary `^` as exclusive-or, `||`, `**`, prefix
  `+ - ^`.  Operand types are strict (D.7.2): arithmetic with
  arithmetic, strings with strings of their own kind.  No FIXED DECIMAL
  result with a negative scale, no scaled FIXED BINARY result.
  Restricted expressions (App. B.6) are evaluated at translation time
  in DEFINE CONSTANT, STATIC extents and STATIC INITIAL.
- *Data (CH37-45):* FIXED BINARY, FIXED DECIMAL(p,q) (a nonzero scale
  only for FIXED DECIMAL, none negative -- D.5.1), FLOAT BINARY and
  FLOAT DECIMAL; CHARACTER(n) and BIT(n), CHARACTER VARYING (**BIT
  VARYING is not G**, D.5.3); PICTURE of fixed-point decimal only, with
  1987's `<...>` insertion and parentheses for negatives (B.7);
  POINTER, OFFSET, AREA, LABEL, ENTRY, FILE, FORMAT (as statement
  names only); arrays with constant, expression and asterisk bounds;
  structures and UNIONs; ALIGNED, UNALIGNED (strings only), DEFINED
  (simple and string overlay, D.5.2), INITIAL with iteration factors
  and `(*)`, VALUE.  **No COMPLEX** (nor its built-ins), LIKE,
  GENERIC, POSITION, iSUB.  The limits taken are PL/I (F)'s (FIXED BIN
  31, FIXED DEC 15, FLOAT DEC 16, strings 32767), so a test within them
  runs on PL/I (F).
- *Storage:* AUTOMATIC, STATIC, BASED (with or without a pointer),
  EXTERNAL/INTERNAL, RESERVED; ALLOCATE and FREE, both with IN(area);
  AREA and OFFSET (pointer and offset convert only through POINTER()
  and OFFSET(ADDR(...)), D.7.2 items 9-10).  **REFER is G**, in one
  simplified form: once, at the end of a structure, its target FIXED
  BINARY (D.5.2).  No CONTROLLED.
- *Conditions (CH17-25, CH82-87):* ON/SIGNAL/REVERT, condition-name
  lists, SNAP, SYSTEM; CONVERSION, FIXEDOVERFLOW, OVERFLOW, SIZE,
  UNDERFLOW, ZERODIVIDE (and NO- forms in prefixes); AREA, ERROR,
  FINISH, STORAGE; BEGINPAGE, ENDFILE, ENDPAGE, KEY, RECORD, TRANSMIT,
  UNDEFINEDFILE; `CONDITION(name)`.  **Not G:** SUBSCRIPTRANGE,
  STRINGRANGE, STRINGSIZE, NAME (D.2.3).  No RETURN inside an ON-unit
  (D.2.2).  A failing mathematical built-in raises ERROR (App. C).
- *I/O (CH96-153):* OPEN/CLOSE of several files, TITLE, LINESIZE,
  PAGESIZE, ENVIRONMENT (ours, documented).  STREAM: GET and PUT,
  FILE or STRING, LIST and EDIT, one list each (D.4.1), the formats F
  and E (two values), P, A, B (with radix), **L** (new in 1987), TAB,
  LINE, X, SKIP, COLUMN, PAGE, R; repeat-DO in data lists.  RECORD:
  READ INTO or SET, with KEY, KEYTO, SIZETO; WRITE FROM with KEYFROM;
  **REWRITE and DELETE are G** (FROM optional on REWRITE).  **No
  DATA-directed I/O** (D.4.3; App. F says why), no LOCATE, no C format.
- *Built-ins (9.5.4):* ABS ACOS ADD ADDR ASIN ATAN ATAND ATANH BINARY
  BIT BOOL CEIL CHARACTER COLLATE COPY COS COSD COSH CURRENTSIZE DATE
  DATETIME DECIMAL DIMENSION DIVIDE EDIT EMPTY EVERY EXP EXPONENT
  FILEOPEN FIXED FLOAT FLOOR HBOUND HIGH IDENTICAL INDEX ISOCHAR LBOUND
  LENGTH LINENO LOG LOG10 LOG2 LOW MAX MAXLENGTH MIN MOD MULTIPLY NULL
  OFFSET ONCODE ONFILE ONKEY ONSOURCE PAGENO POINTER PROD REVERSE ROUND
  SEARCH SIGN SIN SIND SINH SOME SQRT STRING SUBSTR SUBTRACT SUM TALLY
  TAN TAND TANH TIME TRANSLATE TRIM TRUNC UNSPEC VALID VERIFY.  MAX and
  MIN take exactly two arguments (D.6.1).  The enquiries, in `(: :)`
  brackets: DECLARESIZE, NULL, MAXVAL, MINVAL, EPSILON, RADIX.
  PL/I-80's ASCII and RANK are its own additions, not G.

What the corpus does that G does not: of Rosetta's 508 programs plus
the PL/I-80 and Iron Spring samples, `%REPLACE` appears in 37 files,
ITERATE in 23, DATA-directed I/O in about 32, CONTROLLED in 28,
`DO FOREVER` (G's `DO LOOP`, which none of them spells) in 40 --
and implicit declaration, which a grep cannot count, on top.  Much of
the corpus is full PL/I or a vendor's G; P7's verdict file says
*refused (not G)* for those, by feature, and the count of each is what
argues for an extension later.

**P1 -- skeleton.  DONE 2026-12-01.**  pli/ (README there).  A Ragel
scanner; a recursive descent parser that makes a tree of the whole
procedure; one attribute walk over it -- each block's environment
inherited, made when the walk enters the block, so a name may be
declared after its use; each expression's type and HIR value
synthesized, the HIR emitted as the node is visited.  fortran/src's
optimizer and back end by include path, f77's contract headers with
them.  Taken: FIXED BINARY (a halfword to 15, a word past it),
CHARACTER and VARYING, BIT(1), FIXED DECIMAL integer constants,
arrays with constant bounds, STATIC and AUTOMATIC with INITIAL
(iteration factors, `*`), internal procedures and functions, by
reference with dummies, CHARACTER(*) parameters, recursion; DO in
every G form (TO/BY/REPEAT/WHILE/UNTIL, LOOP), IF, SELECT (WHEN ANY,
ALL), LEAVE, GO TO, BEGIN; PUT LIST, SKIP, LINE, PAGE on SYSPRINT by
G's PRINT-file model (8.8.2-8.8.3); MOD ABS MAX MIN SIGN LENGTH
SUBSTR INDEX.  Everything else is refused by name, with its milestone
or the G section that excludes it.

The gate, `pli/tests/run-tests.sh`: 14 programs held to their expected
output byte for byte, and to what PL/I (F) (`.plif`) and Iron Spring
(`.iron`) printed for them, value by value; 18 refusals.  Seven of the
twelve PL/I (F) runs are byte-identical to ours.  Where an oracle
differs, `tests/p1/ORACLE-NOTES` says why and which G section decides:
G's MOD takes the divisor's sign (9.5.4.49) where both oracles give
IBM's non-negative remainder; PL/I (F) types a function's value at the
call by the name's default attributes (IEM0567I), G by its RETURNS;
Iron Spring 1.4.1 loops forever on `DO I = 7;` and dies on `MAX(-X,Y)`.
PUT-LIST's tab rule was first read wrong (t once per item); both
oracles printed G's (once per statement), and the run time follows.

PRIMPL1, named here as P1's, is not a P1 program and not Subset G as
written: it needs GET LIST and PUT EDIT (P5), SQRT (FLOAT, P2), bounds
computed at run time (P3) and `**`, and it divides FIXED BINARY by
FIXED BINARY, which G forbids (9.4.2.5).  tests/p1/sieve.pli stands in
for it; PRIMPL1 is P5's, with its divisions refused.

**P2 -- data.  DONE 2026-12-01**, in five steps (commits P2a-P2e):

- FIXED DECIMAL is packed decimal, S/370's form; a decimal value in an
  expression is an address, the arithmetic the run time's on digit
  arrays, exact before ARITHMETIC-RESULT cuts it; constants folded
  while exact.  G's precision rules for every operator and built-in;
  1/3 is FIXED DECIMAL(15,14).
- FLOAT is the machine's, single to 21 bits or 6 digits, double past;
  `**` by 9.4.2.15's three cases; the mathematical built-ins in
  double with ERROR on a domain difficulty; output rounded half up.
- BIT(n), most significant bit first; BIT(1) from tests in a
  register.  The string built-ins of G 9.5.4.
- Arrays assigned whole, PUT LIST of arrays and of `(items DO spec)`,
  HBOUND LBOUND DIMENSION SUM PROD; characters to numbers with
  CONVERSION.
- Structures and unions: qualification (partial, and none when
  unambiguous), subscripts on any component, layout on natural
  boundaries, assignment and arguments between structures described
  alike, PUT LIST of structures.

Held to the oracles: `tests/p2/ORACLE-NOTES` has every difference.
PL/I (F) parts from G where G chose differently -- App. D.8's decimal
result for a fractional decimal with a binary integer, ROUND's
scale, SUM of FIXED, FLOAT(x)'s precision, edited floats rounded --
and Iron Spring 1.4.1 where it is at fault.  Found on the way, in the
shared back end: its dead-function pass reopened its output with the
selfhost libc's raw open flags, which on a host ended the compile at
the first dead static function (fixed in fortran/src, f77's 673 tests
passing); and the generated scanners named their .rl by an absolute
path (fixed in all three trees).

**P3 -- storage and procedures.**  AUTOMATIC, STATIC, BASED, pointers,
ALLOCATE and FREE, DEFINED, INITIAL, asterisk extents; recursion,
internal procedures and up-level references, ENTRY and LABEL
variables, non-local GO TO, RETURNS, parameter dummies (PL/I passes by
reference, and makes a copy when the types differ -- a classic source
of surprises, held to the oracles).

P3 was done in sub-steps P3a-P3l, each its own commit with its tests
in `tests/p3`.  The calling convention it settled, with pli370 (whose
static areas and save-area chain take the same words): the hidden
result address first (FIXED DECIMAL, strings; for a (*) result an
(address, length) pair the callee fills from a run-time generation),
then the static link of an internal procedure or an ENTRY value, then
per parameter its address, its (*) bounds as (lower, extent) per
dimension and its CHARACTER(*) length.  An ENTRY value is (address,
link); an external procedure taken as one goes through a thunk.
Non-local GO TO is setjmp/longjmp on a jmp_buf in the target's
up-level area.  Recording the oracles found four of pli's own
tests outside G -- self-calls without RECURSIVE, a bare NULL, an
upper bound below the lower, reads of unassigned VARYING members, (4)
'AB' in INITIAL -- each now refused where the compiler can see it.

**P4 -- conditions.**  ON, SIGNAL, REVERT, condition prefixes, ONCODE
and the condition built-ins, the default actions and their messages
(PL/I (F)'s IHE text, as nearly as is useful), ERROR and FINISH.

P4 was done in P4a (a33494e1: the statements, the run-time stack of
ON-units and interrupts, the emitted tests), P4b (7bb6e637: the
oracles) and the math built-ins' OVERFLOW and UNDERFLOW (5ee7e166).
An ON-unit is an internal procedure the run time calls with its
static link through pli_call_unit, which pli370 replaces with a shim;
each block activation that can establish ON-units has a serial, and
every way out of it cuts the stack back.  Enablement is decided at
compile time.  The comments are pli's own lines on stderr, not PL/I
(F)'s IHE text: the ONCODEs are (F)'s, which is where a program
looks.  docs/impl.md has the choices: FIXEDOVERFLOW not raised on
SLOW-32 (G: optional), a CONVERSION ON-unit leaving ONSOURCE as it
was raises ERROR 3799, a normal return where G 6.5.3 Step 4 forbids
one ends the program.

**P5 -- stream I/O.**  GET and PUT, LIST and EDIT, every format item
including PICTURE and remote formats, PAGE, LINE, SKIP, ENDPAGE,
PAGESIZE and LINESIZE, files declared and opened.

P5 was done in P5a (96bdb4e2: files, GET LIST, STRING, the I/O
conditions), PUT LIST's closing blank (f066a8a5), P5b (41e3bd37:
EDIT and pictures), P5c (a0684d55: PICTURE variables, EDIT, VALID)
and the oracles (0e3e3f56), where PL/I (F) agrees with every value
of the EDIT tests.  A format list is flattened at compile time and a
dispatcher at each data item walks it, so a format item's expressions
are evaluated as G says, when reached.  Pictures are G 9.6.2 in
src/pli_pic.h, shared by the compiler and the run time; validation is
G's own definition, re-editing the digits found.  Found on the way:
the shared back end's LICM hoisted a load past another latch's store
(1719cdfb, selfhost ISSUES-122 for the other copies).

**P6 -- record I/O and the preprocessor.**  READ, WRITE, REWRITE,
DELETE, KEYED and SEQUENTIAL and DIRECT access, ENDFILE and KEY;
`%INCLUDE`.  (`%REPLACE` is PL/I-80's and IBM's, not G's -- G spells it
DEFINE CONSTANT; whether to take it as an extension is decided here,
by how much of the corpus it would admit.)

P6 was done in f9cf2587 (oracles 143d9831).  A record dataset is held
in memory while its file is open; rec_load and rec_save are the only
code that touches the host file, the seam pli370's port takes for its
access methods.  %INCLUDE and %REPLACE are a pass over the tokens
between the lexer and the parser.  %REPLACE is not G -- G spells it
DEFINE CONSTANT -- and was taken as an extension on the user's word
rather than by a count of the corpus.

**P7 -- the gates.**  The oracle differential over the corpus with a
verdict file (`swag.py`'s shape); a random program generator held to
Iron Spring (`ffuzz.py`'s shape, without undefined behaviour --
PL/I has less of it than C, its conversions being defined); memcheck
and the LLVM-free HIR paths under the existing sanitizer gate.

Status (2026-12-01): (a) `pli/tests/corpus.py check` -- Rosetta
Code's 508 PL/I programs, Iron Spring the oracle, verdicts in
pli/tests/corpus-verdicts.txt and a reason for every difference in
corpus-notes.txt (each read: G's answer is pli's in all of them); it
found 0**0, decimal FIXEDOVERFLOW, G's default base BINARY and an
AUTOMATIC INITIAL that took the compiler minutes.  (b)
`regression/fuzz/pfuzz.py` -- the generator evaluates its own
programs, G as written there, and is itself held to PL/I (F) on TK5
(`pfuzz.py plf`); Iron Spring, wrong on ^ of a BIT(n) and MOD of a
negative decimal, is only the referee when pli differs.  (c)
(2026-12-02) `regression/run-pli-sanitize.sh` -- pli under ASan and
UBSan over the tests (and under --strict), Rosetta, pfuzz programs
and damaged copies of the tests, clean; and a `pli` sweep in
`run-memcheck.sh` (the suite and 1,000 pfuzz programs on the
interpreter).  memcheck found AUTOMATIC arrays past the linker's 64 KB
stack, run by the DBT over whatever lay below it: pli programs now
link a 16 MB stack.  Its one report on Rosetta is the program's own
(Strip_whitespace...-3 takes SUBSTR past a string's length, which G
9.5.4.70 Step 3 forbids, STRINGRANGE being outside G).  P7 done.  The user's ruling the same day: pli may take
IBM's dialect beyond G -- spellings of what G has, under --strict
refused (pli/docs/impl.md, "Beyond G").

**P8 -- pli370.**  The repository beside fort370 and cobc370, the
front end and run time shared as fort370 shares f77's, the back end
from fort370's with the dynamic save-area chain and in-line decimal.
The PL/I (F) comparison then on the same machine as the oracle,
timings included, as fort370 is measured against FORTRAN H.

**P9 -- the IBM programs (decided 2026-12-02).**  The CBT tape's PL/I
(`~/refs/pli/cbt`, not in git; `~/refs/pli/bin/unxmi.py` reads its
TRANSMIT files): 908 members, ~190,000 lines, most of them the old
SHARE PL/I tape on the overflow tape (files 260-298) -- the ABE
full-screen editor (673 members, 129,000 lines), the Teledyne script
processor, PLEA, Adventure -- and the Scientific Subroutine Package
for PL/I (CBT 783, in the 48-character set).  It is the Optimizing
compiler's language, not G's.  On the first survey pli took 13; the
first refusal of the rest was the preprocessor in 252 and in the 118
include members that are preprocessor procedures, `*PROCESS` in 126
(the survey cut column 1), `DEFAULT` in 75, then scattered things
(PUT DATA, members the tape lacks, MVS service routines).  So, beyond
G, as the spellings were: taken by default, refused under --strict,
each documented in pli/docs/impl.md.

- **P9a, the preprocessor** -- PL/I (F)'s compile-time facilities
  (GC28-8201-4 chapter 16) and the Optimizer's additions (GC33-0009):
  `%DECLARE` (CHARACTER, FIXED), `%` assignment, `%IF`/`%THEN`/`%ELSE`,
  `%DO`/`%END`, `%GO TO` and `%` labels, `%ACTIVATE`/`%DEACTIVATE`
  (RESCAN, NORESCAN), `%PROCEDURE` with RETURN and STATEMENT,
  SUBSTR/LENGTH/INDEX at compile time, replacement with rescanning,
  `%INCLUDE` within; `%PAGE`, `%SKIP`, `%PRINT`, `%NOPRINT` taken and
  ignored.  `%REPLACE` stays.  The oracle: PL/I (F) on TK5 prints the
  preprocessed text (its MACRO and INSOURCE options), so a generator
  of preprocessor programs is held to it as pfuzz is to the generator.
  (2026-12-02) Done: `pli_pp.h`, on characters as IBM's is, before
  the lexer, with `--margins=L,R` for card images (a token runs on
  from column 72 into column 2) and `--pp` to write the preprocessed
  text.  pli370's two probes come out as PL/I (F)'s MACDCK deck does,
  character for character.  On the CBT tape every member now gets
  through the preprocessor but for @HEXCHAR (a string of all 256
  EBCDIC codes, for MVS alone) and the members it includes that the
  tape does not have; the tape's macros needed STATEMENT procedures
  with keyword arguments, a variable passed by reference, IF ... ELSE
  chains through DO groups, and %INCLUDE of a list.  Of its 716
  programs the commonest refusal is now `DEFAULT` (145), then the
  Checkout compiler's `HALT` (110: ABE is built CHECK(YES)).  Rosetta:
  Compile_time_calculation-1 and Boolean_values-2 run (Iron Spring
  runs neither).
- **P9b, DEFAULT** -- `DEFAULT RANGE(...)/DESCRIPTORS ... VALUE(...)`
  (GC33-0009); PL/I (F) does not have it.  (2026-12-02) Done, with
  SYSTEM, and HALT before it (a null statement, the user's ruling:
  ABE is built for the Checkout compiler).  On the tape no program
  stops at DEFAULT now, nor at HALT; what the 259 then met is their
  next wall: null parameter descriptors (`ENTRY(,FIXED)`), binary
  constants (`INIT(1B)`), string repetition factors (`(130)'X'`),
  REFER beyond G's one-per-structure.  Not taken: INITIAL in a rule,
  RETURNS by DEFAULT (no program on the tape needs it), two rules of
  one block giving one attribute differently (the first listed wins;
  neither manual says).
- **P9c, the corpus as a gate** -- a cbt.py beside corpus.py: every
  member compiled, verdicts held; what a program needs that the tape
  lacks (its own %INCLUDE members, MVS service routines) named.  More
  than one external procedure in a source was on the first list; the
  118 turned out to be preprocessor procedures, so it waits until a
  program needs it.  (2026-12-02) Done: tests/cbt.py fetches the 55
  files, unpacks them (tools/unxmi.py), compiles and assembles the 908
  members, and holds tests/cbt-verdicts.txt -- no CRASH or ASM-FAIL
  ever, nothing that compiled refused.  16 compile; 4 of them are
  OPTIONS(MAIN) programs, of 197.  Nothing is run: the programs are
  MVS's.  The walls, commonest first: include texts that are no
  program (120), attributes pli does not know (103), `expected )`
  (96: `1B` binary constants, `(n)'x'` repetition), null parameter
  descriptors (56), names never declared (50), REFER beyond G's
  (46).

**Beyond G (planned 2026-12-04, from the three new IBM books).**  The
same order of authority: G where G speaks, IBM where it does not --
taken by default, refused under --strict, each in pli/docs/impl.md.
What the programs want decided the order.  Of Rosetta's 508, PUT/GET
DATA is in 31, compound assignment 31, CONTROLLED 28, SUBSCRIPTRANGE
21, DEFINE 14, VALUE 14, HANDLE 10, SIGNED/UNSIGNED 7, UNION 5.  (The
commonest refusal, one PROCEDURE per source, 122, is mostly not
demand: 113 of those have no PROCEDURE at all, statements alone,
which no compiler takes as a program.)  The CBT tape's walls are P9's.
The oracles decide the order too: PL/I (F) on TK5 holds only the
classic language, Iron Spring is partial and often wrong, and nothing
at hand runs Enterprise PL/I -- that layer is built from the book,
held to a generator that computes its own answers as pfuzz does.

- **P10, the classic IBM language** (PL/I (F), the Optimizer, MVS &
  VM; PL/I (F) the oracle where it has the feature, the CBT tape the
  corpus): CONTROLLED storage (ALLOCATE/FREE stacking, ALLOCATION);
  PUT and GET DATA; DO with several specifications, and UNTIL;
  SUBSCRIPTRANGE, STRINGRANGE and STRINGSIZE checked where enabled
  (the checked-not-trapped rule above); IBM's FIXED BINARY division
  with a fraction (23 Rosetta refusals; G refuses it, and a G program
  never meets it); GENERIC; the built-ins PL/I (F) has and G does not.
  More than one external procedure in a source belongs here too, but
  waits for the user's word (2026-12-02).
  (2026-12-04) The range conditions done: SUBSCRIPTRANGE, STRINGRANGE,
  STRINGSIZE (ONCODEs 520, 350, 150), a prefix on any statement, and
  IBM's PREFIX option as `--prefix`.  With `--prefix=SUBRG,STRG` the
  suite's programs raise nothing they should not; it found the
  STRINGRANGE revision losing SUBSTR(b,i,1)'s BIT(1) before it landed.
  Rosetta's 17 programs that stopped at them now reach their next
  walls (Gray_code-1 runs; Iron Spring does not).  PL/I (F) agreed on every value but where its book leaves the
  reference undefined (impl.md), and found SIGNAL of a disabled one
  raising it.  Then several specifications in a DO (12 Rosetta
  refusals): each in turn, the body lowered once and the step chosen
  by the specification running; pfuzz writes them now.  Then PUT DATA and GET DATA with a data list (17 Rosetta refusals),
  NAME(file) and DATAFIELD with them; Rosetta's PUT DATA programs
  agree with Iron Spring but for a blank it writes before the
  semicolon, which PL/I (F) does not (its run on TK5 agrees with
  pli's in every column).  Then CONTROLLED, its parameters, and
  ALLOCATION: the storage libpli's heap, as pli370 asked; the CBT
  tape went from 55 members compiled to 88, and Rosetta's Cholesky
  decomposition runs (Iron Spring does not compile it).  Then IBM's
  FIXED BINARY division and FIXED BINARY(p,q) with it (34 Rosetta
  refusals by then): the quotient FIXED BINARY(31, 31-p+q-s), held to
  PL/I (F) in every digit, and pfuzz writes quotients now (its
  generator held to F again).  28 Rosetta programs run that were
  refused, ten of them right where Iron Spring is wrong; the CBT tape
  went from 88 members compiled to 101.  Under G's defaults FIXED is
  BINARY, so a program written for IBM's DECIMAL meets binary
  quotients with fractions: Rosetta's Zeller congruence prints Sunday
  for Christmas 2021, as IBM's own decimal quotients would.  Then
  PL/I (F)'s built-ins G lacks: POLY, ERF, ERFC, COUNT and NULLO (CONJG
  and PRIORITY stay out with COMPLEX and tasking).  F's run found a
  fault of pli's own: GET LIST took the linemark after a line's last
  item with it, so GET SKIP went a line too far (G 8.8.1.4.1 Case 2.4
  leaves it).  Then IBM's implicit conversions among
  computational types, which G App. D.7.2 forbids (the user's word,
  2026-12-05: "it isn't really controllable. But, it is what it is"):
  `N || 'X'`, `TRIM(N)`, `C + 1`, `IF N`, `B + 1`, as assignment
  would convert, and --strict refuses them.  PL/I (F) agrees in every
  value but where G says otherwise (a blank string is 0) or F faults
  (characters to `**`).  30 more Rosetta programs compile (the
  new DIFFERs Iron Spring's fault, the one failure the program's), the CBT tape went
  from 101 members compiled to 123.
  Then several external procedures in one source, as Enterprise PL/I
  reads them (a package with EXPORTS(*)), and an ENTRY with no
  descriptor list called with arguments: the procedure of that name in
  the source if there is one, else the arguments as they are.  Few
  Rosetta programs are made of procedures alone -- most refused for
  "one PROCEDURE" are fragments, a declaration or a loop with no
  procedure round it, rightly refused -- but MVS code declares its
  externals ENTRY bare: the CBT tape went from 123 members compiled
  to 150.
  Then DO with a control variable not arithmetic, REPEAT walking a
  chain of POINTERs (asked for by pli370): the CBT tape to 166.
  Then the ENTRY statement: the body once, a stub per entry that calls
  it with the entry's number; nothing new at link time.  The CBT tape
  to 170 -- most members with ENTRY meet other walls after it -- and
  a preprocessor fault found on the way: a STATEMENT procedure's
  keyword argument kept only what followed its last comma.
  Then ENTRY in internal procedures and with RETURNS(*).
  Then pli370's order for the rest of P10: contextual declaration of
  external entries; a level 1 without members, and LIKE (IBM's rules,
  no chains).  An implicit declaration's context now decides wherever
  it stands.  A wrong-code fault pli370 found: a label was placed
  after the stack level its statement saves.  CBT to 205.  EVENT waits
  on a ruling.  Ruled (user, 2026-12-05): EVENT declared on both
  targets, WAIT on MVS alone; done.  Found on the way: a structure's
  member as an argument went as a dummy, not by reference (wrong
  code since P3).  CBT to 219.
  Then the rest of pli370's list: several labels on a statement,
  contextual CONDITION EXTERNAL, BY NAME, RETURNS of any data
  attributes (G CH62 allows them: a gap, not an extension; PICTURE
  results print edited in PUT LIST), ENTRY members of structures.
  An OFFSET's area was missed by the up-level pre-pass.  CBT to 245.
- **P10, the F round (2026-12-08)**, done in the user's order: adjustable
  structure extents, DISPLAY/REPLY, LOCATE and READ IGNORE, *PROCESS
  continued, iSUB defining, F's character-string and floating-point
  pictures, negative scale factors, and the sort interface (IHESRTA-D,
  PLISRTA-D) -- each held to F on TK5 where F has it, OS/360
  Sort/Merge for the sort, and each in pli370.  **What F has that pli
  still refuses**, in the order to take it (the user, 2026-12-08: the
  small gaps first, a few at a time):
  1. UNSPEC of a CHARACTER(*) or BIT(*) parameter (a G built-in on a G
     parameter: a gap, not an extension).
  2. A scale factor past the precision, FIXED DECIMAL(3,5) (IBM's
     0 <= q <= 127; the other half of the negative scales).
  3. The T, I and R pictures (a digit with the sign overpunched) and
     Y (a zero digit blank) -- numeric pictures G leaves out.  Then
     the F(n) scaling factor at a numeric picture's end (F's Section
     D), which the negative scales make natural; sterling pictures
     (6, 7, 8, G, H, M, P) stay out.
  4. PLIDUMP and PLICKPT -- F's IHEDUMx and IHECKPS: a dump of what
     the run time knows on PL1DUMP; a checkpoint, which SLOW-32 has
     no restart for, not taken, with the code F gives when CHKPT has
     no DD (12 for SYSCHK, 8 for a ddname named; measured on TK5).
  5. The CHECK condition and its prefix: each assignment to a name
     listed, and each label reached, printed.  Done 2026-12-09, held
     to F on TK5 (impl.md says what is raised where); a member of an
     array of structures is still refused.
  6. EVENT on record I/O (READ ... EVENT(e)) and on DISPLAY: the I/O
     done at once and the event complete; WAIT on SLOW-32 too.  Done
     2026-12-09 with COMPLETION, STATUS, event assignment, BUFFERED
     and UNBUFFERED, held to F on TK5 (impl.md).
  7. EXCLUSIVE files, UNLOCK, NOLOCK: one program, so every lock is
     its own and granted.  Done 2026-12-09, held to F on TK5.
  8. COMPLEX, and with it the C format item: the type, its
     arithmetic and built-ins (REAL, IMAG, CONJG, COMPLEX), and its
     I/O.  The large one.  Stage A done 2026-12-09, held to F on TK5:
     the type, constants, + - * /, = and ^=, REAL, IMAG, CONJG,
     COMPLEX, ABS and the pseudo-variables, conversion to and from
     real values and to characters, PUT LIST and PUT DATA, RETURNS,
     SUM and PROD.  Stage B: ** and the mathematical built-ins done
     2026-12-09 (F's values and ONCODEs, all but LOG(0)'s); GET,
     conversion from characters and the C format item done the same
     day.  Stage C, the other built-ins that take COMPLEX and complex
     pictures, the same day: item 8 done.
  9. Multitasking -- TASK, PRIORITY, CALL ... TASK -- and DELAY.  DELAY
     done 2026-12-09 on the user's word, F agreeing on TK5.  The
     tasks themselves are not done, by the user's ruling the same
     day: the language offers them and next to no one used them --
     one program of the CBT tape's 908 attaches a task, none of
     Rosetta's 508 -- so nothing is retooled for them.  CALL with
     TASK, EVENT or PRIORITY and the TASK attribute are refused by
     name (tests/refuse/calltask, dcltask).  Item 9 closed.  Had
     they been done: fibers inside libpli, each task a stack of its
     own from the heap and a switch of sp and the saved registers,
     no change to SLOW-32 -- the cost is in libpli's per-task
     condition state and in memcheck's one-stack model.  Should
     SLOW-32's own cooperative tasking ever want more, that is the
     side to come at it from.
- **P11, the workstation conventions** (the Windows guide): the
  ENVIRONMENT options and record types IBM gives a byte-stream file
  system -- `TYPE(LF)`, `CRLF`, `FIXED`, `VARLS`, `LLZZ`, `U`, RECSIZE --
  in place of the run time's home-grown form (a 4-byte length before
  each record, which no IBM type is); `DD:ddname` beside the `DD_title`
  environment variables pli reads now.  These are SLOW-32's alone and
  do not go to pli370, which keeps the mainframe's datasets (RECFM,
  LRECL and the DD statement); the seams are open_dataset and
  rec_load/rec_save.  As IBM does it both ways -- the z/OS book has no
  TYPE option, and the Windows guide takes the mainframe's ENVIRONMENT
  options (BUFFERS, NCP, REGIONAL(2), ...), ignores them, and flags
  them only under LANGLVL(NOEXT) -- the front end reads every
  ENVIRONMENT option and hands it to a hook of the target's (as
  ISOCHAR's is), which says whether it is used, ignored or refused --
  no fixed list in the front end, so pli370's classifier takes IBM's
  whole list (CONSECUTIVE, REGIONAL(n), F/FB/V/VB/U, CTLASA, BUFFERS,
  KEYLENGTH, ...) and SLOW-32's takes the workstation types and
  ignores the mainframe's, with a warning under --strict.
  Exception already taken (5b145386): SYSIN read as RECORD from
  standard input is cards, one to a line, 80 columns -- the Windows
  guide allows READ from stdin only with a record length of 1, which
  would make the mainframe's card programs unrunnable here, and the
  mainframe's own SYSIN is 80-column cards.
  *The first piece, when there is one: `TYPE(U)`* (added 2026-12-09),
  a file with no records at all.  Only OPEN and CLOSE take it as
  statements; the rest is built-ins, defined in the V3R3 Language
  Reference (415-416): `FILEREAD(f, p, n)` reads up to n bytes of f to
  the storage at p and returns how many it read, `FILEWRITE(f, p, n)`
  writes likewise, p a POINTER, or an OFFSET declared with its AREA;
  FILESEEK and FILETELL (C's fseek and ftell, the origins -1, 0 and 1)
  go with them.  It needs nothing of the record forms, so it does not
  wait for them.  The program that wants it is a CSV converter: over
  STREAM input it agrees with its C++ original byte for byte but for a
  last line with no newline, which a stream file does not show and
  TYPE(LF), discarding the LFs, need not either; and read in blocks it
  would not pay for a line at a time.
- **P12, the Enterprise layer** (the V3R3 book alone; the messages
  for what is an error): first what is a statement or an attribute --
  compound assignment (`+=` and the rest), VALUE, SIGNED and UNSIGNED
  FIXED BINARY, LIMITED, NONASSIGNABLE -- then the types: DEFINE
  ALIAS, ORDINAL, DEFINE STRUCTURE with HANDLE, UNION.  Not planned:
  ATTACH (threads), the XML and Java built-ins, WIDECHAR until a
  program wants it.

## Names

- `pli/` in the tree; the compiler `pli`, the driver `s32pli
  prog.pli -o prog.s32x` (s32f77's shape).  A container image only
  when there is something to ship.
- **pli370** for the S/370 side, beside fort370, cobc370 and pasc370.
  The name says PL/I, not Subset G, so it stays right if it grows.

## Open questions

- ~~SLOW-32 first through P7, or pli370 at P3?~~  Decided
  2026-12-01: **pli370 starts at P3**, now, in its own repository
  beside fort370, seeded with pli's front end as of P1 and the tests
  with their oracle outputs.  The two sides go back and forth: the
  front end is fixed here first and pulled there by hand (as p7 is
  pulled into pasc370); what S/370 needs from P3's storage model, P4's
  conditions and P2's decimal is decided once for both.
