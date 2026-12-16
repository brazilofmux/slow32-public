# Fortran 90/95 in fortran/

2026-11-08.  The user: "Let's do Fortran 90.  We've been positioning for it."
The last two weeks set this up:
- the backend copies resynced;
- ffuzz (f77 against flang, gfortran deciding);
- COMPLEX*16;
- reference LAPACK as the corpus.

Fortran 90/95 is where the Fortran story says "enough", and PL/I may follow
(the case against it is in the 2026-11-08 conversation: F90 brings the new
stress, and the four HIR backend copies should be merged first).

## The compiler grows; the backend does not

fortran/'s f77 grows into a Fortran 90/95 compiler; Fortran 77 stays a
subset of it, so the FCVS (192/192), tests/f77 and ffuzz keep holding it.  It
is one pass with no AST: statements become HIR as they are parsed, and the
inliner re-lexes a callee's text.  Each F90 feature below says how it fits
that, and none needs anything new in the HIR backend (stage08's, shared):
- **Internal procedures (CONTAINS).**  F90 nests them one level and forbids
  passing one as an actual argument (F2008 allowed that).  So host
  association lowers in the front end: an internal procedure gets hidden
  arguments, the addresses of the host's variables it names.  No static
  link, no trampolines.
- **Recursion (RECURSIVE)**: the frame is already per call.  Today's static
  promotions (SAVE, DATA, main's arrays) stay what they are.
- **ALLOCATE, pointers**: runtime calls and addresses.
- **Assumed-shape arrays, sections, pointers to arrays**: a descriptor (base,
  and per dimension a lower bound, extent and stride) built and read in the
  front end.  A call to an explicit-interface procedure passes the
  descriptor; old-style calls pass the base, as now.
- **Array expressions, WHERE, FORALL**: loops the front end generates around
  the element expression, as the implied-DO of I/O already is.  The shape
  comes from the left side or a scan of the statement, before the right
  side is parsed.
- **Derived types**: a layout computed by the front end; components are
  offsets.
- **Modules**: a module's public interface written to a file at compile
  time (`.f77mod`, a text form of the symbol table) and read by USE; the
  code is an ordinary object.  Order of compilation is the user's, as with
  every Fortran compiler.

## Milestones, each held to gfortran and flang before the next

1. **LAPACK's Fortran 90.**  What reference LAPACK, BLAS and LAPACK's own
   test programs use, so the LAPACK suites run under f77.  Today 2,024 of
   2,185 library files and 1,159 of 1,235 testing files compile.  The rest
   need, in fixed form:
   - `::` and attributes (INTENT, PARAMETER, DIMENSION, SAVE, ALLOCATABLE),
     CHARACTER(LEN=n) and CHARACTER(n);
   - `== /= < <= > >=`, double-quoted strings, `!` comments anywhere;
   - EXIT, CYCLE, construct names, RECURSIVE;
   - array sections: as actual arguments, and as the target of a scalar
     assignment;
   - ALLOCATABLE arrays with ALLOCATE and DEALLOCATE;
   - intrinsics: CEILING, HUGE, TINY, EPSILON, EXPONENT, MAXLOC and MINLOC,
     and elemental intrinsics in PARAMETER (DCMPLX(0D0,0D0)).

   Then LAPACK built by f77, its suites run, and held as `run-lapack.sh`
   holds flang: no more over the threshold than gfortran.

   **Status 2026-11-08 (591e8847):** every fixed-form file compiles, all
   3,492 of SRC, BLAS, TESTING and INSTALL.  The suites can't run yet,
   though: 44 files are not fixed form.  31 are free form (`.f90`, `.F90`):
   - the modules LA_CONSTANTS and LA_XISNAN;
   - the newer xLARTG, xLASSQ, xNRM2 and xROTG;
   - the DMD routines and their tests.

   The other 13 are `.F` files that need the preprocessor's conditionals
   (`#if defined(_OPENMP)`, `#ifdef`, `#elif`, `#else`, `#endif`; no
   macros), the suite drivers xCHKEE and xCHKAA among them.  Between them
   they need:
   - milestone 2;
   - the conditionals;
   - a slice of milestone 4: modules with PARAMETERs and procedures, USE
     with ONLY and renames (`wp=>dp`), KIND (`REAL(wp)`, `0.0_wp`), a
     generic interface, and internal procedures.

   That is the order now: milestone 2 and the conditionals, then that
   slice of 4, then the suites.  Linking flang's objects instead is the
   shortcut ruled out.

   **Done 2026-11-08 (b577e857): LAPACK built by f77 passes its suites.**
   `regression/run-lapack.sh --f77` builds reference LAPACK, BLAS and the
   test programs with f77 and runs every suite but DMD.  The result:
   - 90 of 90 suites print what gfortran's build prints;
   - 5,199,980 tests, the same count as the host;
   - one over the threshold, which the host has too;
   - 4.5 minutes on the M5.

   On the way, from milestone 2 and the slice of 4: free form, the
   conditionals, kinds, modules (`.mod` files), USE, generic interfaces,
   internal procedures, automatic arrays, CPU_TIME.

   It found defects, all fixed, each with a gate:
   - COMMON blocks were private to each file: tests/multi/, the new
     gate for programs of several files;
   - automatic arrays were taken silently, on a slot of one element;
   - Infinity and NaN were formatted as numbers;
   - two wrong-code bugs in the HIR backend all four compilers share
     (selfhost ISSUES-116 and 117).  117 is reachable from C, so stage08
     had it too.

   Left out: the DMD routines and their four suites, which USE
   ISO_FORTRAN_ENV (Fortran 2003, REAL64 from F2008).  The user's ruling,
   2026-11-08: "DMD is out for now".

   Open: the opt-in copy-in mode (`F77_COPYIN=1`, off by default and in no
   gate) faults on LAPACK's DTRSYL3.
2. **Free-form source** (`.f90`), long names, `&` continuation, `;`.

   **Done 2026-11-08**, with milestone 1's run: free form, then construct
   names on DO, DO WHILE and block IF (END DO, END IF, ELSE, ELSE IF,
   EXIT and CYCLE carry them, held to gfortran's rules), and DO with no
   loop control.  Checking the names found three things Fortran 77's IF
   blocks took silently: a second ELSE, ELSE IF after ELSE, and text
   after END IF.  EXIT from a named IF is Fortran 2008's, refused.
3. **Arrays**: whole-array and section expressions and assignment, strides,
   array constructors, assumed-shape dummies, automatic arrays, WHERE, and
   the array intrinsics (SUM, PRODUCT, MAXVAL, MINVAL, DOT_PRODUCT, MATMUL,
   TRANSPOSE, RESHAPE, SPREAD, SHAPE, SIZE, LBOUND, UBOUND, ANY, ALL, COUNT,
   PACK, UNPACK, CSHIFT, EOSHIFT, MERGE).

   **Done 2026-11-09.**
   - Reductions of any array expression, with MASK, and with DIM on any
     rank.
   - SIZE, LBOUND, UBOUND and SHAPE.
   - WHERE, the statement and the construct.
   - Sections as actual arguments, copied in and out unless plainly
     contiguous.
   - Assumed-shape dummies, through the descriptor above.  The scan and
     the `.mod` file tell a caller which dummies take one; anything else
     gets the array's storage, packed if needed.
   - The array-valued intrinsics: MATMUL, TRANSPOSE, RESHAPE, SPREAD,
     PACK, UNPACK, CSHIFT, EOSHIFT, MERGE, and MAXLOC and MINLOC without
     DIM.
   - Constructors anywhere an array may be, arrays among their values;
     array expressions as actual arguments and I/O items.
   - CHARACTER arrays in all of the above: assignment (a substring of
     each element too, C(:)(2:3)), expressions, sections as actuals,
     assumed-shape dummies, the intrinsics.
   - RESHAPE's ORDER; an array SHIFT and BOUNDARY.
   - Array-valued functions, internal and module (milestone 4's, done
     here because a result like that had been stored to every element
     as if it were a scalar).  The callee copies its result to the heap
     at each return and fills in the caller's descriptor, hidden
     argument 0; the caller names it as a hidden array, as it does
     MATMUL's.

   How the array-valued ones fit one pass: before a consumer's loops
   (an assignment's right side, a reduction's arguments, a WHERE mask, a
   call's actuals, an I/O list), each array-valued reference in its text
   is evaluated whole into a heap temporary.  The text is then rewritten
   to name a hidden assumed-shape array that holds it (`f77_hoist`), and
   the temporaries are freed after the consumer.  Still nothing new in
   the HIR backend.

   Found on the way, all pre-existing:
   - an array-valued FUNCTION's result was stored to every element of
     the target as a scalar;
   - the shapes in an array expression were never checked: N = N(1:2)
     read past the section (checked now where the extents are
     constants, as gfortran checks them);
   - a generic interface ignored the actuals' rank and called its rank-1
     specific for every array;
   - an array right after a dot operator (.NOT. K) was not seen as an
     operand, and as the target the overlap check missed it:
     L(2:5) = K(1:4) .AND. .NOT. L(1:4) read elements already stored;
   - TRIM of an array was trimmed elementwise;
   - MAXVAL of no INTEGER elements was -HUGE, not -HUGE-1;
   - a whole LOGICAL array in list-directed output printed 1 and 0;
   - a whole CHARACTER array was its first element: D = C assigned C(1)
     to D(1) and stopped (now refused);
   - two ELSEs in one IF, ELSE IF after ELSE, and text after END IF were
     taken silently.

   Still refused by name, for milestone 4: an array-valued function
   through a generic interface, or with ENTRY; CHARACTER and COMPLEX*16
   module functions; TRANSFER of CHARACTER.  Not yet written, F90
   intrinsics outside the array ones: ADJUSTL, ADJUSTR, REPEAT, SCAN,
   VERIFY, ACHAR, IACHAR, INDEX's BACK.
4. **Procedures and modules**: modules and USE (ONLY, renames,
   PUBLIC/PRIVATE), explicit interfaces, OPTIONAL and keyword arguments,
   generic interfaces, operator and assignment overloading, internal
   procedures, SELECT CASE, RESULT, KIND and SELECTED_*_KIND.

   **Status 2026-11-09: done** (operator and assignment overloading
   landed with milestone 5's derived types, adfddbc6):
   - SELECT CASE; RESULT and RECURSIVE;
   - module variables, through a block of the module's own, laid out as
     COMMON's; PUBLIC and PRIVATE;
   - OPTIONAL and keyword arguments, PRESENT;
   - internal procedures using their host's variables: the host's
     locals they name are static, its dummies reached through a table in
     its frame whose address they take as a hidden argument;
   - interface bodies, and generic interfaces of them in any unit;
     keywords and array-valued results through generics;
   - CHARACTER and COMPLEX*16 module functions; SELECTED_REAL_KIND and
     SELECTED_INT_KIND anywhere; TRANSFER with CHARACTER;
   - the CHARACTER intrinsics ADJUSTL, ADJUSTR, REPEAT, SCAN, VERIFY,
     ACHAR, IACHAR, INDEX's BACK.

   Found on the way, pre-existing: an undeclared dummy named as a host's
   PARAMETER took the PARAMETER's value; ELSE and ELSE IF without the
   construct name in a named IF were refused; IMPLICIT in a contained
   procedure did not give its letters back from the host's IMPLICIT
   NONE.  Still refused by name: ENTRY in an array-valued function, a
   generic of scalar and array-valued functions where an array is wanted
   (a RECURSIVE host's locals in its internal procedures came with the
   leftovers, bf5ad581).
5. **Derived types and pointers**: TYPE, components, structure constructors,
   POINTER and TARGET, ALLOCATABLE components (as in F95's TR), NULLIFY and
   ASSOCIATED, pointers to arrays.

   **Status 2026-11-09: done.**  Derived types (a8c334cd), functions of a
   derived type (531c403e), POINTER and TARGET with NULLIFY, ASSOCIATED,
   pointer arrays and pointer dummies (7cf3b5fe), defined operators and
   ASSIGNMENT(=) (adfddbc6) -- INTERFACE OPERATOR(op), .NAME. operators
   binary and unary, through USE ONLY and PUBLIC/PRIVATE -- and
   ALLOCATABLE components (b9893620).  Refused by name: a defined
   operation on array operands (a specific with array dummies; F95's
   ELEMENTAL came with milestone 6), an operator's array-valued function.

   Found on the way, pre-existing: a generic whose specifics differed
   only in a derived type called the first (silent); a module procedure
   could not reach a later sibling or itself through a generic; two
   USEs' generics of one name were not merged; a module re-exported
   neither the procedures nor the generics it had by USE.
6. **Fortran 95**: PURE, ELEMENTAL, FORALL, NULL(), default initialization,
   CPU_TIME, and the F95 deletions noted as warnings, not removals.

   **Status 2026-11-09: done.**  WHERE in full (a WHERE inside a WHERE,
   masked ELSEWHEREs, construct names), the PURE, ELEMENTAL and RECURSIVE
   prefixes, CPU_TIME and the small additions -- KIND on CEILING and
   FLOOR, DIM on MAXLOC and MINLOC, I0 and F0.d, a ! comment in NAMELIST
   input (1a7ac6fb); default initialization of components and `=> NULL()`
   (dfdb0b77); ELEMENTAL procedures, defined operators and defined
   assignment on arrays (db2362dc); FORALL, statement and construct
   (7818d37f); the deleted features as warnings (4cb3db4d).  Automatic
   deallocation of ALLOCATABLE locals at RETURN was there already and has
   its tests now.

   The deletions -- a DO variable or loop control expression that is not
   INTEGER, ASSIGN, the assigned GO TO, an assigned FORMAT, the H edit
   descriptor, PAUSE, a branch to an END IF from outside its IF -- all
   still compile.  Free-form source gets one warning for each; fixed
   form, which is Fortran 77's and the FCVS's, gets none.

   Found on the way, all there before:

   - the compiler crashed in the unit scan on a FUNCTION whose CHARACTER
     length names a constant; an END that names its unit was not checked
     (1a7ac6fb);
   - a SAVEd ALLOCATABLE array of a host was deallocated at RETURN when
     an internal procedure named it; a named constant of the enclosing
     unit was not visible inside a derived type's definition; a whole
     array component of a scalar POINTER structure was read from the
     pointer's slot (dfdb0b77);
   - generic, defined-operator and defined-assignment resolution did not
     tell LOGICAL from INTEGER (db2362dc);
   - an array assignment whose value overlaps its target through a
     POINTER, a TARGET or a structure component stored without a
     temporary (c0640bbe);
   - a FUNCTION or SUBROUTINE spliced into its caller left its names
     there, and the caller's next new name of the same spelling was the
     callee's variable (e4f95346);
   - SELECT CASE inside a WHERE construct was accepted (7818d37f);
   - an I/O list's implied DO with a REAL or DOUBLE PRECISION variable
     counted in integers; a DO or implied DO took a LOGICAL, COMPLEX or
     CHARACTER variable, an array or a PARAMETER, and a constant step of
     zero; an unformatted WRITE of an INTEGER*2 or LOGICAL*1 FUNCTION's
     result wrote a fullword, and of INT(H) of an INTEGER*2 H two bytes;
     a host variable an internal procedure names only against a keyword
     (DO X = ..., PRINT F) was not seen as the host's (e2f6d2fa).

## gfortran's corpus through f77 (2026-11-10)

The measure this plan promised and had not set up: gfortran's own 3,222
execute tests through f77, native gfortran as the oracle
(`regression/run-f77-corpus.sh`, the harness flang's corpus uses with
`--f77`; verdicts in `fortran/tests/gfortran-verdicts.txt`).  Most of the
corpus is past Fortran 95 and f77 refuses it by name.  The first run, with
f77's own suite, FCVS, the fuzzer and LAPACK all green:

| | first run | now |
|---|---|---|
| refused by name | 1,819 | 1,820 |
| agree with gfortran | 599 | 644 |
| compiled, another answer or exit | 124 | 86 |
| would not link | 28 | 21 |
| killed the compiler | 1 | 0 |

What it found, all fixed (commits 3b63366f, 6347260a, 92dae301, e41ec23d and
the one after):

- **Wrong code.**  A unit with a SAVEd or initialized variable (`, SAVE ::`,
  `:: V = value`) or a PARAMETER array spliced into its caller.  An internal
  procedure not hiding a module's entity of its name; a local declaration,
  or a USE, not hiding a sibling procedure.  DOT_PRODUCT of LOGICAL arrays.
  Real MOD through an INTEGER quotient, and the sign of a zero from MOD,
  MODULO, FRACTION.  TRIM(S) or (S) as an actual being S itself; the right
  side of a defined assignment likewise.  An ELEMENTAL SUBROUTINE's value
  argument reading what earlier calls defined.  A vector subscript that is
  an expression.  An absent OPTIONAL argument passed on, to a procedure or
  to an intrinsic.  ASSOCIATED over a dimension of one element.
  DEALLOCATE's STAT= losing an earlier error.
- **ENTRY**, in Fortran 77 as well: an entry of a CHARACTER FUNCTION
  returned one character, one of a LOGICAL FUNCTION was no LOGICAL, one of
  another type than its function changed the function's type; in a module
  an entry was no entity of the module.
- **Silent acceptance.**  Operators and intrinsics took operands of any
  type (`1 + 'A'`, `MIN('FOO', 'BAR')`, `.NOT. 5`, `IABS(1.5)`).  A numeric
  READ of text that is no number gave 0.  OPEN took any ACCESS= and FORM=,
  and ACTION= was not held.
- **Files.**  A sequential file kept its old records past a shorter
  rewrite: WRITE and ENDFILE now end it.  WRITE with IOSTAT= left the
  variable unset.  BACKSPACE, ENDFILE and CLOSE took no IOSTAT= or ERR=.
- **Formatted output.**  G editing's choice of F or E; Ew.0; G0; fields
  wider than 64 characters, which overran the runtime's buffers; EN's
  carry; a field's leading blanks after a T.
- **The compiler itself.**  More than 64 actual arguments overran its
  arrays.

What is left, each read and judged:

- **Errors inside an I/O statement**: done 2026-12-15, with the manual's
  chapter 11.  ERR=, END= and IOSTAT= were taken only where the statement
  began; a condition met among the items (a field that is no number, a
  record too short, the end of an internal file) printed its message and
  stopped.  The runtime now keeps the condition, leaves the item it was met
  in, passes over the rest and gives the status at the statement's end
  (libf77.c, fio_die).  Eighteen of gfortran's tests came right with it.
- **Non-advancing output is written as it is made**, so a T back over it
  and a later statement's continuation of it do not meet (two tests).
- **gfortran's own choices**, which the tests pin: its IOSTAT numbers; the
  run-time checks it makes (MATMUL's shapes, ENDFILE twice, RANDOM_SEED's
  sizes); padding in COMMON for alignment; which operand of .AND. it does
  not evaluate; a continued character constant with no `&`; F0.d of a
  value below one written without its zero; its NAMELIST layout (f77
  writes FORTRAN H's, `&END` and all, by fort370's ruling).
- **Past Fortran 95**, met only at run time or at link: ACCESS='STREAM',
  assignment to an unallocated ALLOCATABLE, structures in a NAMELIST, and
  gfortran's extension procedures (ABORT, FGETC, SECNDS, LSTAT, ...), which
  are undefined symbols at link.
- **Limits**: unit numbers above 999 (99 until 2026-12-15); OPEN of unit 5 or 6; PAD='NO'; an
  array section as an internal file;
  DELIM= in NAMELIST output; a host variable an internal procedure names
  only in an EQUIVALENCE.

## Two more instruments (2026-11-10)

Both look where the output-comparing gates cannot.

**The compiler under the sanitizers** (`regression/run-f77-sanitize.sh`, a
gate; 05fec21e).  f77 built with AddressSanitizer and UBSan compiles every
Fortran source at hand, 8,829 files.  First run: 1,178 files with a report;
now none.  The instruction selector read `h_kind[-1]` on ordinary Fortran 77
(a dead ADDI's operand); after a refusal the compiler went on to optimize
and generate what the refused statement left; a DATA substring out of range
was written past the compiler's own image; long names overran message
buffers; constants were folded by conversions C leaves undefined, so one
source was two programs on two hosts; an INTEGER literal too large wrapped.
The same build of stage08 cc over 1,007 C files, of s32-cobc over 1,279
COBOL sources in both formats, and of the assembler and linker over 480
programs found nothing that was theirs.

**Accept-invalid** (`regression/fuzz/fmut.py`, a report).  Each program of
`fortran/tests/f77` is changed in one place, thirty ways, and both
compilers are asked only whether they take it.  Of 9,030 mutants, gfortran
refused and f77 compiled 956 on the first run; 394 now.  Fixed: a name
typed twice; a unit with no END, at the end of the file or before the next
unit; PROGRAM with no name or more than one; a declaration of nothing
(`INTEGER`, `INTEGER I1, I2,`); a statement label on two statements;
IMPLICIT NONE twice; an IF whose condition is no LOGICAL; a unit that is no
INTEGER; a LOGICAL assigned a number, and the reverse.  Found writing the
manual's chapter 5 (2026-12-15): an IMPLICIT letter typed twice, an IMPLICIT
after a type statement, dimensions given twice, SAVE of a dummy or of a
COMMON member, a FUNCTION's result in COMMON or in DATA, a LOGICAL value
for a numeric DATA item and the reverse, an item given two initial values
(gfortran keeps the first, f77 kept the last), a second unnamed BLOCK DATA.
Found writing chapter 7: a DO variable changed in its loop (by assignment,
READ or another DO), a labelled DO ending on a GO TO, STOP, RETURN, an
arithmetic IF or a construct's statement (gfortran only warns of the
arithmetic IF).  Chapter 8: a function that is not PURE referred to in a FORALL or
from a PURE procedure (f77 had kept PURE and never read it).  Chapter 9:
a PRIVATE component reached outside its module, a structure of a type
without SEQUENCE in COMMON or EQUIVALENCE, and DEALLOCATE of a pointer
to something ALLOCATE did not make (it was free()d; gfortran aborts).
Chapter 10: a store into an INTENT(IN) dummy; a reference through an
explicit interface whose actuals are of the wrong number, type, or rank
(an array for a scalar, a scalar for an array), or give a value where the
dummy is INTENT(OUT) or (INOUT); a generic reference two specifics match;
a name two modules give to different things (the last USE's was taken);
an OPTIONAL dummy with no explicit interface; PURE's rules on dummies,
I/O, STOP and variables not its own; an ELEMENTAL procedure's array dummy.
Valid programs it found wrong: another ENTRY's name read as a variable
called the entry; an interface body for a dummy procedure was refused;
`CALL P(F(A(1:3:2)))` passed P the section and not F's value.
Chapter 11: END= in a WRITE; an IOSTAT= or INQUIRE variable of the wrong
type (the runtime stored through it); a control given twice; REC= with `*`;
a constant OPEN or CLOSE does not know; a constant as an internal file;
INQUIRE by unit and file at once.  At run time, an INTEGER read from a word
that begins with T or F (0 or 1), a LOGICAL read from a number, an INTEGER
past its range; REC= on a sequential file and formatted I/O on an
unformatted one.  Valid programs it found wrong: a file overwritten shorter
kept its old end if its unit was opened again or the program ended with no
CLOSE; records of more than 1,023 characters were cut, and unformatted ones
of more than 64 KB refused; an internal file that was an ALLOCATABLE or
adjustable array; and a CHARACTER*(*) dummy's hidden length copied on entry
over another dummy's register (every parameter is now emitted at entry,
f77_params_keep).
Chapter 12 (2026-12-15): an item under a descriptor not its type's (1.5
under I3 was 1, 3 under F5.1 was 3); `1e`, `1..5` and a quoted number in
input; more hexadecimal digits than the item holds; a repeat count of zero,
T0, A0; a string in a format used for input.  Valid programs it found
wrong: an INTEGER read under Gw.d (12 under G4.2 was 0) or written under it
(3 under G5.2 was 03), LOGICAL and CHARACTER read under G; `3*'a b'` in
list-directed input, taken as text to the first blank; a scale factor under
F rounded in binary before the digits were made; Ew.dEe whose exponent did
not fit, written wider; `2/`; formats past 1,023 characters and groups past
16 deep.  Right here and not in gfortran: G10.3 of 9.995 (the REAL is
9.99499988, so 9.99), G10.1 of 0.95, and A6 of a two-character record into
a CHARACTER*4 (blanks, as flang has it).  A jump into an IF construct is taken, as gfortran takes
it under -std=legacy: its goto_1.f holds old code to it.

Left, and read:
- a SUBROUTINE or FUNCTION statement's own form (`SUBROUTINE S X)`), a
  FORMAT with no opening parenthesis, a constant named in two PARAMETERs:
  not checked yet;
- an actual argument of another type, rank or count than a unit of the
  same file declares (about fifty), where the interface is implicit: f77
  does not check such a call against its callee, as no Fortran 77
  compiler had to;
- an INTEGER constant expression that overflows;
- a second PROGRAM statement in a main program (forty-two): taken, on
  purpose -- forty FCVS files as distributed open with the card twice.

## Fortran 90 and 95: where it stopped (2026-11-09)

All six milestones are done.  After milestone 5 the list of what a
Fortran 90 program could still trip on was worked off:

- initial values of arrays and structures, PARAMETER arrays (c7d811cc);
- the intrinsics that were missing (f97d18a8);
- vector subscripts (2b43a055);
- non-advancing I/O with SIZE= and EOR=, B/O/Z editing, the rest of
  OPEN's and INQUIRE's specifiers, a NAMELIST group in column 1
  (0a658b23);
- arrays of structures in expressions and I/O, implied DOs whose items
  need evaluating first, a constructor in a WHERE, a RECURSIVE host's
  locals in its internal procedures, ASSOCIATED with an array or section
  TARGET, a derived type renamed by USE (bf5ad581);

and then milestone 6, above.

Gates at the pause: tests/run-tests.sh 593/0, FCVS 192/192, ffuzz 2000
of 2000 the same as flang, LAPACK built by f77 printing what gfortran's
build prints in 90 of 90 suites (5,199,980 tests).

What is left is refused by name, none of it accepted and wrong.  The
ones a program is likeliest to meet:

- a defined operation on array operands whose procedure is not
  ELEMENTAL (it takes arrays), and an operator whose function is
  array-valued;
- ALLOCATABLE dummies and function results, POINTER function results
  (the first two are the F95 TR's, the third is Fortran 90's);
- a type with ALLOCATABLE components: no structure constructor, no
  array assignment, no ALLOCATABLE component of such a type in turn; as
  an INTENT(OUT) assumed-shape array, like a type with default
  initialization;
- a component of an array of structures whose size does not divide the
  structure's (a CHARACTER*3 beside an INTEGER);
- a pointer to an ALLOCATABLE component; a vector subscript on a vector
  subscript;
- a local a RECURSIVE host first names in its executable text
  (implicitly typed) and its internal procedures use;
- ENTRY in an array-valued function; a generic of scalar and
  array-valued functions where an array is wanted; array-valued
  functions of assumed CHARACTER length, INTEGER*2 or LOGICAL*1; a
  module function of assumed CHARACTER length; a function whose result's
  length is not a constant, CHARACTER(LEN=N) :: F with N a dummy (a
  local or a dummy of such a length is taken, since 2026-12-15);
- TRANSFER to a structure; DIM= that is not a constant, outside SIZE,
  LBOUND and UBOUND;
- in constant expressions: a component of a structure PARAMETER,
  RESHAPE's PAD and ORDER, COMPLEX comparisons, TRANSFER and SHAPE, an
  elemental intrinsic of an array, the intrinsics Fortran 2003 added
  there (ATAN, EXP, ...);
- a host's statement function in an internal procedure (it had compiled
  to a call of an external of its name, which the linker could not find);
- in FORALL: a WHERE in its body; an assignment that reads what it
  assigns when the target is an assumed-size array, a POINTER or
  ALLOCATABLE component, or a structure with ALLOCATABLE components; a
  pointer assignment that does; an index a statement function of the
  unit names;
- a POINTER as a DO variable;
- NULL() as an actual argument; an array-valued dummy FUNCTION;
- kinds: INTEGER and LOGICAL are kind 4 (and the extensions INTEGER*2
  and LOGICAL*1, which have no kind number), REAL 4 and 8, COMPLEX 4
  and 8.

Not diagnosed -- a program that breaks these rules compiles, and does
what it does:

- PURE's remaining constraints: SAVE or an initial value for a local, a
  pointer assignment or ALLOCATE that reaches a variable not its own, a
  reference to a procedure of another file that is not PURE;
- a file open on two units at once;
- two specifics of a generic that no reference could tell apart, when no
  reference tries; an interface body that differs from the procedure;
- a FORALL that assigns one element twice, a FORALL stride or a DO step
  that is zero only at run time, a LOGICAL constant as the bound of an
  implied DO among constants;
- a GO TO into the body of a DO from after it, or into an IF, a WHERE or
  a FORALL; a DO variable redefined through an argument or COMMON while
  its loop is active.

INTEGER*2 and LOGICAL*1 are storage widths, not kinds: a variable, an
array element or a FUNCTION's result of the type is written at its width
(two bytes or one in an unformatted record, seven columns in a list), and
anything computed from one -- S + S, ABS(S), (/ S, S /) -- is an INTEGER.
gfortran keeps kind 2 where every operand has it.

Processor-dependent and left different from gfortran: the layout of
NAMELIST output.  (`STOP 'text'` wrote nothing until 2026-12-14; it now
writes `STOP text` to standard error, as gfortran does.)

Where gfortran departs from the standard and f77 does not, the tests pin
f77's output (`<name>.expected`) instead of asking the oracle:

- `x%p(2:6) = a(1:5)` with `x%p => a`, and `e1(2:6) = e2(1:5)` in a
  FORALL with `EQUIVALENCE (e1, e2)`: gfortran stores without a
  temporary;
- a FORALL inside a FORALL whose inner bounds name the outer index, with
  a mask or reading what it stores: gfortran 14 reads a freed
  temporary, and its executable dies or prints garbage;
- a FORALL whose body calls a PURE function that reads the assigned
  array by host or use association: gfortran lets the function see the
  stores;
- a FORALL statement as the last statement of a labelled DO: gfortran
  refuses it.

What would come next if this resumes: the gfortran corpus
(regression/run-flang-corpus.sh's programs, built by f77 with recorded
verdicts) is the measure this plan promised and has not been set up; and
Fortran 2003 is not started and waits for a ruling.

## Under memcheck (2026-11-11)

The reference interpreter's memcheck mode (`slow32 -m`,
tools/emulator/memcheck.h; gate `regression/run-memcheck.sh`) watches what a
program reads: uninitialised values that are used, dead frames, freed
blocks, null pointers.  f77's suite, the FCVS and gfortran's corpus ran
under it with every gate green, and four defects were there:

- **A static array's frame bytes.**  Every local array had its frame bytes
  from the moment it was declared, and COMMON, SAVE, DATA or EQUIVALENCE
  made it static afterwards without giving them back.  A subroutine that
  declared `COMMON /LCS/ X0(3,100000), XIN(3,100000)` had a 4.8 MB frame it
  used none of, on a 64 KB stack.  It ran, on the DBT, which does not check
  the stack's lower bound (docs/SPEC.md 6.2 leaves the gap between regions
  to the engine); the reference interpreter faults, which is how gfortran's
  pr45578.f90 came to light.  LAPACK's suites and the corpus had run this
  way.  Large locals are placeholders now until the declaration part closes
  (`f77_place_large`).  Test: commonframe1.
- **An automatic array in a spliced routine.**  The scan that keeps a unit
  with an automatic array from being inlined looked for the dimensions only
  after the entity's name, and not at all in a CHARACTER or TYPE statement:
  `INTEGER, DIMENSION(N) :: A` was spliced, and A had one element a
  dimension on its caller's stack -- stored past, over the locals declared
  before it -- and its address went to `free` at RETURN, which the allocator
  turned away.  The scan sees every form, and a splice that meets one anyway
  is an error by name.  Test: f90autosplice1 (its answer was wrong).
- **An absent OPTIONAL argument was read.**  Handing an intrinsic its own
  optional argument (`SCAN(S, T, BACK)` with BACK absent) loaded BACK
  through its null address and masked the value afterwards.  It loads from
  a block of zeros in libf77 instead.  f90optintr1 is silent under memcheck.
- **A whole ALLOCATABLE array assigned before it is allocated** is a
  Fortran 2003 program (the assignment allocates it).  f77 stored nothing
  and went on, and the next read of the array was from address 0.  It stops
  by name at run time now.  Test: stop/unalloc1; the corpus's
  realloc_on_assign_15.f90 goes from agreeing by accident to refused.

What memcheck cannot see is in its header: an overrun inside a frame or
between two globals is addressable either way.

## Oracles and corpora

- **flang** builds SLOW-32 programs from the same source: the same machine and
  libm, nothing to allow for.  **gfortran** decides when the two differ.
- **ffuzz** grows with each milestone, f77 against flang.
- **gfortran's own test corpus** (the 3,222 execute tests run-flang-corpus.sh
  uses, ~/refs) measures f77's progress, with recorded verdicts like
  flang's.
- **Reference LAPACK** and its suites (milestone 1).
- The **FCVS** and **tests/f77** keep Fortran 77 whole throughout.

## What not to do

- Nothing new in the HIR backend for F90's sake.  A feature that seems to
  need it is lowered differently.
- No F2003 or later (classes, ASSOCIATE, submodules, coarrays) without a
  ruling.
- No silent acceptance: what is not implemented is refused by name, and a
  type or construct that reaches code not written for it stops the unit (the
  COMPLEX*16 guard's discipline).
