# The SLOW BASIC language

SLOW BASIC is the BASIC of QBasic 1.1 (QuickBASIC 4.5's interpreter),
with GW-BASIC's line-numbered habits and a few extensions of its own.
This file says which, rule by rule.  It is what the compilers agree
with -- s32-sbc, the SLOW BASIC compiler, for all of it; s32-bc, the
QuickBASIC compiler, for the part QBasic 1.1 loads (sbc/README.md) --
and what the interpreter is held to.

## Authority

Ruled 2026-11-01:

1. **QBasic 1.1 is the authority** wherever it has the feature.  Its
   behaviour is not taken from manuals: each rule below was probed on
   QBasic itself, run headless under dos-monster (`~/x86`), and the
   suites below compare whole programs against it.
2. **GW-BASIC** decides line-numbered behaviour QBasic lacks.  (No
   runnable GW-BASIC oracle yet; its MIT-licensed source is in
   `~/refs/basic/GW-BASIC`.)
3. **Every deviation is written down here** -- under *Extensions* when
   SLOW BASIC has more, under *Differences* when it behaves otherwise.

## Programs

Line numbers are optional and are labels; so are `name:` labels.
`GOTO`, `GOSUB`, `RETURN`, `RESUME`, `ON ... GOTO/GOSUB` and `RESTORE`
take either.  `IF c THEN 60` and `ELSE 60` are jumps.  A single-line
`IF` takes the rest of the line, colons and all.  `GO TO` and `GO SUB`
may be spaced.  `STOP` and `SYSTEM` end a program run from a file.
A line may have a number and then a `name:`.

A `_` that begins no name continues its line, and the rest of that line
is a comment.  `IF c THEN REM ...` is a whole single-line `IF`; `IF c
THEN ' ...` begins a block.  `[` and `]` are `(` and `)`.  A character
that is no token, a string literal longer than 255 characters and a name
longer than 63 are refused when the program loads.  A `_` inside a name
is an extension; names longer than 40 characters, or that are reserved
words (`word_reserved`, src/lexer.c, each tried on QBasic), are what
QBasic refuses: the interpreter and s32-sbc take them where they can,
s32-bc does not.

Block statements (`IF ... END IF`, `DO ... LOOP`, `WHILE ... WEND`,
`SELECT CASE`, `SUB`, `FUNCTION`) nest as in QuickBASIC.  A `GOTO` may
go anywhere in its program unit -- into a block, out of a loop and
back -- because every unit is run as flat code with explicit jumps
(`src/lower.c`).

### FOR and NEXT

- The start, the limit and the step are evaluated once, in that order,
  and each is made the counter's type before the counter is set: `FOR I%
  = 1 TO 3.5` goes to 4, and a limit of 40000 there is an `Overflow`.
- The variable is the counter, so the body may change it.  `NEXT` adds
  the step and looks at the sum before a SINGLE counter rounds it: `FOR X
  = 0 TO 1 STEP .2` runs five times, the sixth sum being a little over 1.
  (QBasic's sum has 80 bits, and a DOUBLE loop can differ in its last
  turn where the limit itself was computed.)
- A `NEXT` that is the only one of its `FOR`, in the `FOR`'s own block,
  belongs to it however it is reached, and a loop left by `GOTO` or
  `RETURN` is forgotten.  QBasic loads only such programs.
- In a program unit with any other `NEXT` the loops are matched as they
  run, as in GW-BASIC: `NEXT` steps the most recent running loop of its
  variable (or the most recent of all if it names none), dropping loops
  left above it.  So a `NEXT` may stand inside an `IF` (`IF c THEN PRINT
  x;: NEXT Z`), and two `FOR`s may share one.  A `FOR` there replaces a
  running loop only if it is its own; an inner `FOR` of the same variable
  leaves the outer loop running.
- `NEXT J, I` is `NEXT J` then `NEXT I`.
- A loop that runs no times skips past its `NEXT` in the text.  A `FOR`
  with no `NEXT` of its variable anywhere after it is `FOR without
  NEXT` when the program loads; a `NEXT` with no `FOR` before it,
  `NEXT without FOR`.
- A `NEXT` whose `FOR` never ran (a `GOTO` into the body) steps by 0
  towards a limit of 0, or by 1 for an INTEGER counter whose `FOR` writes
  no `STEP`, as QBasic's does.

### SELECT CASE

With an INTEGER or LONG test each `CASE` value is made that type before
it is compared: 3.4 matches 3, and 40000 is an `Overflow` for an INTEGER.
A `CASE ELSE` ends the search wherever it stands.  `IS` may be left out
(`CASE > 4`).

### IF

A line's `THEN` and `ELSE` may have nothing after them, and `ENDIF` is
`END IF`.  The compiler wants a block `IF`, its `ELSEIF`, `ELSE` and `END
IF` at the start of their lines, after labels and colons, as QBasic does.
`EXIT WHILE` and a `DO` with a condition at both ends are extensions.
`ON n GOTO` takes 0 to 255; the rest is an `Illegal function call`.

## Types

| Suffix | Type | Size | `AS` | `DEF`*type* |
|---|---|---|---|---|
| `%` | INTEGER | 16 bits | `INTEGER` | `DEFINT` |
| `&` | LONG | 32 bits | `LONG` | `DEFLNG` |
| `!` or none | SINGLE | IEEE single | `SINGLE` | `DEFSNG` |
| `#` | DOUBLE | IEEE double | `DOUBLE` | `DEFDBL` |
| `$` | STRING | up to 32,767 | `STRING [* n]` | `DEFSTR` |

Names without a suffix are SINGLE unless a `DEF`*type* says otherwise.
`A` and `A!` are one variable, and so are `A` and `A%` where `A` was
declared `AS INTEGER` (a `DIM`, a parameter, a `SHARED` or `STATIC`) or
is a `CONST` of an INTEGER; another suffix on such a name is a name of
its own here and a load error in QBasic.  `DEFINT Z-A` is `DEFINT A-Z`.
TYPE records hold fields of these types, and `R.X%` is `R.X`.

A `CONST`'s value is worked out as the program loads, when it is made of
literals, CONSTs and operators: it is so wherever the `CONST` stands,
run or not, and a value there is not (`1 / 0`, a `CONST A%` of 40000) is
a load error.  A SINGLE one is rounded to a single.

### Arithmetic

- Integer arithmetic keeps the wider type of its operands (LONG if
  either is) and is an `Overflow` past that type's range: `32767 + 1`
  and `200 * 200` are Overflows, `32767& + 1` is 32768.
- `/` is always a float.  `\` and `MOD` work on integers, rounded half
  to even, and truncate; their result is an INTEGER if both operands
  are, else a LONG, a float counting as one (`7.7 \ 1 * 20000` is
  160000).  `x / 0` is `Division by zero` and `0 / 0` an `Overflow`;
  `-32768 \ -1`, of two INTEGERs, is QBasic's `Division by zero`.
- `^` is always a float (`2 ^ 15` is 32768).  `0 ^` a negative power, and
  a negative number `^` a fractional one, are `Illegal function call`.
  A power of 2^32768 or more is an `Overflow` at once; any other value
  past a DOUBLE's range is one where it is stored or printed.  (QBasic
  computes in the 8087's 80 bits: `1D200 * 1D200 / 1D200` is 1D200
  there, an `Overflow` here, and a last digit can differ.)
- A float result is a SINGLE unless a DOUBLE or a LONG is among the
  operands (`100000 / 3` is 33333.33333333334, `SQR(2&)` a DOUBLE).  It
  is computed in double precision and rounded to a single only when it
  is stored -- into a variable, an array element, a field, a `FOR`
  variable, by `READ` or `INPUT` -- or printed.  So `16777216! + 1 -
  16777216!` is 1, and `Y# = X / 3` keeps every digit.  A single out of
  range is an `Overflow` when it becomes one (`Y# = 1E+38 * 10` is
  fine; `PRINT 1E+38 * 10` is not).
- Conversion to an integer rounds half to even (`CINT(2.5)` is 2,
  `X% = 32767.5` is an Overflow).  The logical operators work on such
  integers, and their result has the type `\`'s would: `3.1 AND -1.5`
  is `3 AND -2`, 2, a LONG.
- QBasic calls a LONG product of exactly -2147483648 an `Overflow`; here
  it is that value.
- Comparisons give -1 or 0 and chain left to right.

Precedence, tightest first: `^` (left to right), negation, `*` `/`,
`\`, `MOD`, `+` `-`, the comparisons, `NOT`, `AND`, `OR`, `XOR`, `EQV`,
`IMP`.  So `-2^2` is -4, `2^3^2` is 64, `NOT 1=2` is -1.  A `-` or a
`NOT` may also begin an operator's right operand, and takes there all
that binds tighter than itself: `2 ^ -2 ^ 3` is `2 ^ -(2 ^ 3)`, and
`2 * NOT 3 + 1` is `2 * NOT (3 + 1)`.  A comparison of two characters
may have them in either order and apart: `=<`, `> =`, `><`.

### Literals

An integer literal is an INTEGER up to 32767, a LONG beyond (or with
`&`).  `&H`, `&O` (or `&` and octal digits) and `&B` literals up to `&HFFFF` are 16-bit INTEGERs
(`&HFFFF` is -1), longer ones LONGs.  A literal with a point or an
exponent is a SINGLE unless it has `#`, a `D` exponent, or more than 7
mantissa digits counting leading zeros (`0.0000001` and `3.14159265`
are DOUBLEs, `1234567.` a SINGLE).  A literal out of its type's range is
an `Overflow` when the program loads, `&H` without digits too.

## Output

`PRINT` writes numbers QBasic's way: a space or the minus sign before,
a space after; up to 7 significant digits for an INTEGER, LONG or
SINGLE and 16 for a DOUBLE; fixed point while the digits fit, else
`1.234568E+07` or `1.234567890123457D+16`; no `0` before the point
(`.5`); never `-0`.  `STR$` is the same without the trailing space.
`WRITE` writes numbers without either space.  `PRINT` takes `USING` and
its format at its start or after other items, once.

The screen is 80 columns (or 40, by `WIDTH`):

- `,` moves to the next 14-column zone; past the last zone that fits,
  to a new line.  In a file the zones go on without wrapping,
  by a column that is a byte (255, then 0).
- An item that does not fit in what is left of the line starts the
  next one; a string longer than a line wraps by character.  Filling
  column 80 exactly leaves the wrap pending, so no blank line follows.
- `TAB(n)` to a column already passed goes to the next line; `n` past
  the width wraps around it.  A `PRINT` ending in `TAB()` or `SPC()`
  ends no line.
- `CHR$(13)` and `CHR$(10)` start a new line, `CHR$(9)` goes to the next
  stop of 8, `CHR$(7)` beeps (it reaches a terminal and nothing else).
- `CHR$(11)` is home, `CHR$(12)` a `CLS`, and `CHR$(28)` to `CHR$(31)`
  move the cursor right, left, up and down inside the viewport.  The
  other control characters take a column, and `SCREEN(r, c)` gives them
  back; a terminal shows a space for one.

`LPRINT` writes to standard error, with its own column (`LPOS`) and its
own width (`WIDTH LPRINT n`).

## The text screen

25 rows (43 or 50 by `WIDTH , rows`), kept in memory, so that `SCREEN`,
`CSRLIN` and `POS` work whatever the output is.  A terminal is driven to
match.  As QBasic, held to it by tests/textctl.bas and textpages.bas:

- `CLS` clears the `VIEW PRINT` rows and the last row, `CLS 0` all, `CLS 1`
  nothing (in text), `CLS 2` the `VIEW PRINT` rows.
- `WIDTH` to another size clears in plain colors, ends `VIEW PRINT` and
  keeps the program's colors; to the same size it does nothing.  Columns
  are 40 or 80, else error 5.
- `SCREEN 0` in text does nothing.  A change of the burst argument (0 or
  not) clears every page; a change of page, or of mode, makes the colors
  7 and 0.
- `SCREEN , , a, v` and `PCOPY`: 8 pages, each with its text and cursor.
- `KEY ON` draws the keys' texts in the last row, which `LOCATE` then
  does not reach; `KEY OFF` clears it.
- `LOCATE`'s cursor arguments and `COLOR`'s border are checked and have no
  effect; a foreground of 16 to 31 is steady, and reads back as blinking.

## Input

`INPUT [;] ["prompt" {;|,}] v, ...`: a `;` after the prompt adds `? `,
a `,` does not; `INPUT;` keeps the cursor on the line.  Fields are
separated by commas; a string may be quoted.  A field that is not a
number where one is wanted, or too few or too many fields, is `Redo from
start` and the prompt again; a number too large for its variable says
`Overflow` first, and one too large for its own `%` or `&` `Type
mismatch`.  In a number blanks do not count, `&H` and `&O` are taken, and
no digits at all are 0.  `LINE INPUT ;` keeps the cursor on the line too.
When standard input is not a terminal the line read is echoed, so a run
with its keys piped in reads like the screen.

`INPUT$(n)` and `INKEY$` give Enter as `CHR$(13)`.  At a terminal keys are
read as they are struck, not shown, from the first one asked for until
the next `INPUT`; `^C` still stops the program.

`DATA` items are raw text: unquoted strings, empty items and `+` signs
are fine, and `READ` decides by its variable's type.  A quoted item
read into a number is a `Syntax error`.

## Files

`OPEN` in both its forms, with `ACCESS`, `LOCK` and `SHARED`; file
numbers 1 to 255; sequential, `RANDOM` and `BINARY` files; `FIELD`,
whose strings are the record buffer's bytes; error numbers.  All of it
was probed on QBasic, and `src/fileio.c` is the whole of it but the
values' forms (`eval.c`, `eval_get_value`).

- `EOF` of a `RANDOM` or `BINARY` file is whether the last `GET` (or
  `INPUT$`) found less than it asked for.  A `GET` past the end gives
  zeros.
- A string without a fixed length has its length in 2 bytes before it in
  a `RANDOM` file, and is as long as the variable's is in a `BINARY` one.
- `INPUT #` and `LINE INPUT #` end a line at a LF, a CR, or both;
  Control-Z ends a file open `FOR INPUT`.
- `PRINT #`, `WRITE #`, `INPUT #` on a `RANDOM` file are its buffer's.

Where it is the host's way and not DOS's:

- Lines are written with a LF alone (in a record buffer, with CR LF), so
  a LF inside an item ends a line too, and `LOF`, `LOC` and `SEEK` of a
  text count fewer bytes.
- Names are the host's: `\` becomes `/`, a drive's letter and the spaces
  at the end go, case is the host's, and any length will do.
- `SCRN:`, `CONS:`, `CON`, `KYBD:`, `LPT1:`, `PRN` and `NUL` are devices;
  `COM1:` is error 68.
- As many files as the host allows may be open, where DOS allowed 15.
- `LOCK` and `UNLOCK` are checked and do nothing.
- `FILES` sorts, and gives no free space.
- `NAME` to a name in use is error 58, as QBasic's help says; under the
  DOS of the tests QBasic gave 5.

## Random numbers

`RND` is QuickBASIC's generator: the same numbers as QBasic for the
same program.  `RND(0)` repeats the last number, `RND(-n)` reseeds from
the bits of `n`, `RANDOMIZE n` reseeds from `n`, and `RANDOMIZE` alone
asks `Random-number seed (-32768 to 32767)?`.

## Arrays

An array used before any `DIM` has subscripts up to 10 in each of its
dimensions.  A `DIM` with constant bounds makes its array before the
program runs (QuickBASIC's static arrays), so a reference may come
before it; `OPTION BASE` counts in the order of the text.

`DIM` is a declaration throughout: a variable `AS` a type, a record and a
`STRING * n` are there before their `DIM` is reached, or if it never is.
`ERASE` zeroes a static array and takes a dynamic one away.  A subscript,
a dimension of `LBOUND` or `UBOUND`, or a number of subscripts the array
does not have is error 9; a `REDIM` of a parameter's array that a `DIM`
of constant bounds made is error 10.

`CLEAR` makes every variable, `STATIC` ones too, what it was at the start
(records and `STRING * n`s included), takes the dynamic arrays away,
closes the files, sets `READ` back to the first `DATA` and forgets the
error handler, the event traps and the pending `GOSUB`s.  A `CONST`
keeps its value.  In a procedure it is error 5.

Not QBasic's: arrays have at most 8 dimensions (QBasic's most is 60),
bounds and subscripts may be past 32767, as may an array's size past
64K, so error 9 comes where QBasic says Overflow; and `REDIM PRESERVE`
keeps what both arrays have (s32-bc refuses it, as QBasic does).

## Records

`TYPE` is known from the start of the program, wherever it stands, and a
field may be `AS` another `TYPE`: `D.S.A.X`.  Whole records are assigned,
`SWAP`ped, passed, `GET` and `PUT` where both are of one `TYPE`; a
record in a record is one too.  `LSET` copies the bytes of a record into
one of another `TYPE`, as many as the shorter has, and `LSET` and `RSET`
take an element or a field.  Colons may separate the fields.

`SHARED R AS T` in a procedure must name a record the main program has
(QBasic also makes one there that only the procedures share).

## Functions

A place or a count in a string (`LEFT$`, `RIGHT$`, `MID$`, `INSTR`,
`SPACE$`, `STRING$`, `CHR$`) is an INTEGER, else Overflow, and a place is
from 1: `MID$(A$, 0)` is error 5, and so is a `MID$` statement whose
place is no character of its string.  `VAL("&H8000&")` is 32768, the last
`&` making it a LONG as in a literal.

`DATE$` is `MM-DD-YYYY`.  `DATE$ =` and `TIME$ =` set the program's
clock, which `TIMER` reads too, and not the machine's.  `ENVIRON
"NAME=value"` sets a variable for the rest of the program, and
`ENVIRON$(n)` is the nth, `NAME=value`.  `MKSMBF$`, `MKDMBF$`, `CVSMBF`
and `CVDMBF` are for numbers in Microsoft's binary form.

## Errors

`ERR` is QuickBASIC's error number (11 Division by zero, 53 File not
found, ...) and the messages are its wording.  `ERL` is the last line
number before the statement that failed, 0 in a program without line
numbers, or none to 65529.  `ON ERROR GOTO`'s handler is in the main
program, and serves the procedures too: `RESUME` and `RESUME NEXT` go back
into the procedure, `RESUME label` out of it.  `RESUME` in a procedure is
refused, and with no error it is error 20.  `RESUME 0` is `RESUME`.

`RESUME NEXT` goes past `END SELECT` from an error in `SELECT CASE`'s value,
to a `CASE`'s own body from one in its test, and past the jump of `IF c
THEN 100` from one in `c`.  `ERROR n` takes 1 to 255.  A value that `READ`
could not use is still the next one.  (QBasic, all of it, probed; after an
error in a `CASE` test its `RESUME` has lost the `SELECT`'s value, ours does
the whole `SELECT CASE` again.)

A trap's handler runs with its trap stopped, and its `RETURN` turns the trap
on again, unless the handler said `OFF`.

An error that stops the program is told with the line of the statement
it happened in, the innermost (`error_at`, src/error.h), by all three.

## SUB and FUNCTION parameters

As in QBasic: a variable, an array element or a record's field passed as
an argument is passed **by reference** -- the procedure's parameter is
that variable, and assigning it changes the caller's.  An argument in
parentheses, `CALL S((A))`, or any other expression is passed by value,
converted to the parameter's type.  A variable, element or field whose
type is not the parameter's is `Parameter type mismatch`.  An element, an
element's field and a `STRING * n` are copied in, and back out when the
call returns, the first argument last, as QBasic does it; the same as
aliasing unless the procedure also reaches the thing another way.
(s32-bc copies a record's `SINGLE` field so too, which QBasic does not.)

A call without `CALL` may begin with a parenthesis: `S (A), B`.  An array
parameter may have a number in its parentheses.  `END SUB` and `END
FUNCTION` end either kind, and `EXIT SUB`, `EXIT FUNCTION` and `EXIT DEF`
leave whichever they are in.  A procedure takes up to 16 parameters
(QBasic's most is 60).  A `CONST` in a procedure is its own, also where
the main program has one of the same name.

A FUNCTION's name is the FUNCTION everywhere: in an expression in its own
body it is a call of itself, with no arguments too.  Its type is its
suffix's, or the DEFtype's where it is defined, and its name without the
suffix is it.  A parameter or a `STATIC` hides a FUNCTION declared or
defined before it.

`DATA` in a procedure is the program's, in the text's order, and
`RESTORE` anywhere names a label of any part of the program, the main
program's first.  `SHARED` and `STATIC` in a block of a procedure hold
for all of it.  `STATIC` takes `AS` any type, a record and `STRING * n`
too; in a `SUB ... STATIC` an array may be made by use.

## DEF FN

`DEF FNname(params) = expression`, or the lines from `DEF
FNname(params)` to `END DEF`, with `FNname = value` among them and `EXIT
DEF` to leave (`EXIT FUNCTION` and `EXIT SUB` leave it too, in QBasic as
here).  Parameters are the function's own and by value, typed by their
names or by `AS`.  Every other name in it is the main program's, also
when a `SUB` or `FUNCTION` calls it, or another `DEF FN` with a parameter
of that name -- all but what it declares `STATIC` and its `CONST`s.  Its
`DIM`s and `DATA` are the main program's as well; its labels are its own.
With no value given, it is 0 or an empty string.

`DEF FN` functions are global; `FNM` with no parentheses calls a
`DEF FNM` with no parameters, and an `FN` name with no `DEF FN` is
`Function not defined`.  `FN M` is `FNM`.  One may be used before the line
that defines it; in its own body it may not (QBasic, s32-bc).

## Memory, ports, CHAIN and RUN

An address is a segment, `DEF SEG`'s, and an offset; each, and a port, is
from -65536 to 65535, 16 bits of it, and error 6 past that.  `POKE` and `OUT`
take an `INTEGER` and put its low byte.  What is there (src/machine.c): the
640K of a PC, which keep what is put in them; the program's own variables,
where `VARSEG` and `VARPTR` say; some of the BIOS's data; the text screen's
pages at B800, 4096 bytes each (2048 in 40 columns), and `SCREEN 13`'s
pixels at A000; the VGA's color and status ports.  Anything else reads 0, a
port 255.  `FRE` and `SETMEM` give a PC's numbers, and `CLEAR`'s sizes are
only checked.

`CHAIN` gives the next program `COMMON`'s variables by position.  Their types
are compared: a `STRING * n`'s n too, and a record's size, whatever its
fields, its bytes going over.  The first list may be the longer or the
second.  `COMMON /name/` is for programs linked together, and `CHAIN` does not
pass it.  An array that only `COMMON` names is error 9 until a `DIM`.  The
file is looked for as it is written, `.BAS` added to a name with no
extension, then in small letters.  Open files, memory, the screen and `RND`'s
sequence stay; `RUN` closes the files and starts `RND`, `DEF SEG`, `WIDTH`
and `VIEW PRINT` again too.

## Extensions

Beyond QBasic, kept on purpose:

- Functions: `ATN2`, `ASIN`, `ACOS`, `SINH`, `COSH`, `TANH`, `ASINH`,
  `ACOSH`, `ATANH`, `LOG10`, `LOG2`, `ROUND`, `MIN`, `MAX`, `FLOOR`,
  `CEIL`, `INSTRREV`, `TRIM$`, `REPLACE$`, `REVERSE$`, `BIN$`, `JOIN$`,
  `FILEEXISTS`, `DIR$`, `CURDIR$`.  In QBasic these names are free, and a
  program that takes one has it: a variable `MAX` is always one, and a
  program that stores into `MAX(i)`, declares or passes the array, or
  has a `SUB` or `FUNCTION` of the name, has no function `MAX`.
  `TRACE` and `SPLIT` are names except where their statements stand.
  `MIN` and `MAX` take two arguments or more.  `ROUND(x, n)` takes a half
  up (-2.5 is -2); a negative n rounds to tens, hundreds.  `BIN$` gives
  as many bits as `HEX$` (16 of an INTEGER).  Out of a function's range
  is error 5; `JOIN$` of an array never made is error 9.
- Statements: `SPLIT s$, delim$, array$()`, `TRACE ON/OFF` (statement
  line numbers), `EXIT WHILE`, `$INCLUDE`.
- `OPTION EXPLICIT`, anywhere, has the whole program's variables and
  arrays declared, each in its own program or procedure (`DIM`, `REDIM`,
  `COMMON`, `CONST`, `STATIC`, `SHARED`, a parameter, `SPLIT`'s array).
  One that is not is `Undefined variable`, told before the program runs.
- `&` between expressions concatenates them as strings.

## Graphics

The graphics statements are QBasic's, drawn on the tube (see README.md):
`SCREEN` 1, 2, 7, 8, 9, 11, 12 and 13 with their pages, `PSET`, `PRESET`,
`LINE`, `CIRCLE`, `PAINT`, `DRAW`, `GET`, `PUT`, `COLOR`, `PALETTE`,
`PALETTE USING`, `VIEW`, `WINDOW`, `PMAP`, `POINT`, `CLS`, `PCOPY`.
Less obvious rules, each as QBasic 1.1 was seen to have it:

- A color is its low byte, then the mode's last color if past that.  -1 is
  no color given, except to `PSET` and `PRESET` (255), and any other
  negative is error 5 in `CIRCLE`.
- A pixel's coordinate is a SINGLE rounded to a LONG, of which 16 bits are
  kept; past a LONG is `Overflow`.
- The last point is set before a statement's errors are found.
- A page the mode has not is error 5 before anything changes; a change of
  page takes `COLOR`'s foreground back.
- `CLS` and `CLS 1` clear `VIEW`'s viewport and leave the text's cursor;
  with no `VIEW`, and for `CLS 0`, all the screen; `CLS 2` the text's rows.
- `DRAW` and `PLAY` take blanks anywhere, inside a number too, and one `;`
  after a number or where one could be.  `DRAW` has drawn what precedes an
  error.
- Text is drawn in the picture in the foreground on 0, 8, 14 or 16 pixels
  high; `SCREEN(row, col)` reads it back from the pixels.  `WIDTH`'s rows
  that the mode has not (43 or 50 but in 9, 25 in 11 and 12) end it.
- `PALETTE USING` checks every value before it uses any.

## Differences from QBasic

Known, and kept until there is a reason:

- **Intermediate precision.** QBasic keeps intermediates in the 8087's
  80-bit format; SLOW BASIC in double.  A single's seventh digit can
  differ after a long computation (NBS P138, the Lunar game).
- **Checks QBasic makes when it loads a program** that SLOW BASIC does
  not: a `DIM` after the array was used, a `DEF FN` or label defined
  twice, an exponent too long to read, some syntax QBasic refuses.
  Where both refuse a program they do so in their own words.
- **`PRINT USING`** in exponent form: QBasic prints a few values with a
  garbled exponent, which is not copied.  An exact tie in a DOUBLE's 16th
  digit may round the other way.
- A `FUNCTION` with a parameter of its own name is refused; QBasic takes
  one with the same suffix.
- Text printed in a graphics mode is drawn in the picture and goes to
  standard output too.  Modes 3, 4 and 10 are refused, as on a machine without
  their adapters (QBasic takes 10 on a VGA).  Under `WINDOW`, `POINT(2)`
  and `POINT(3)` follow `DRAW`; QBasic's are stale.
- `CALL ABSOLUTE` is `Advanced feature unavailable`; `SHELL` prints that
  it is not supported.  `SOUND` and `PLAY` are silent, and take the time
  QBasic's take.  `STOP` ends the program.

## How it is checked

- `tests/run-tests.sh` -- the unit programs (`--update` rewrites the
  expected outputs after a checked change).
- `tests/exprqb.py` -- random expressions held to QBasic 1.1.
- `tests/nbs.py` -- programs run on SLOW BASIC and on QBasic 1.1, output
  compared byte for byte (QBasic's cached in `~/.cache/sbasic-oracle`).
  On 2026-11-01:

  | Corpus (`~/refs/basic/nbs-ecma55-test`) | Same output | Same error | Both refuse | Differ |
  |---|---|---|---|---|
  | `NBS/`, 208 Minimal BASIC tests | 119 | 58 | 7 | 1 (P138) |
  | `basic_computer_games/`, 99 | 86 | -- | -- | 1 (lunar) |
  | `fast/`, 64 feature tests | 49 | 6 | 8 | 0 |

  The rest are programs QBasic stops on with a load-time check SLOW
  BASIC lacks, or does not finish.
