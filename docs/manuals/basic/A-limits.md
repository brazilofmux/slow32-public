# Appendix A: Limits {-}

Most limits of SLOW BASIC lie far past what a QBasic program can have, for
QBasic had to fit in 640K.  Where `sbasic` and the compilers differ, the table
says so.  A source past one of its limits is refused, with the line.

## The source {-}

| | |
|---|---|
| A line | any length; QBasic takes 255 characters |
| Characters of a name | 63, all of them significant; 40 in `s32bc`, as in QBasic, a record with its field counted as one |
| A string constant | 255 characters |
| A line number | 0 to 2147483647 |
| `$INCLUDE` | 16 files deep |
| Blocks in blocks: loops, `IF`, `SELECT CASE` | 1000 deep |
| Parentheses and calls in one another | 200 deep |
| Operators in one expression | 1000 |
| Items of `DATA`, `PRINT`, `SHARED`, `CASE` and other lists | any number |
| Labels of one `ON ... GOTO` | 255 can be chosen |

## The program {-}

| | |
|---|---|
| `SUB`s, `FUNCTION`s and `DEF FN`s | any number |
| Parameters of a procedure or a `DEF FN` | 16 |
| Arguments of `MIN` and `MAX` | 16 |
| Dimensions of an array | 8 |
| Fields of a `TYPE`, `TYPE`s in `TYPE`s | any number |
| Statements | some 13,000 for `sbasic`, 8,000 for `s32bc`, 1,500 for `s32sbc` |

The last line is an estimate, as statements differ in size.  A compiled
program may have one to two megabytes of instructions of its own, which is as
far as a call reaches, and `s32sbc` writes far more for a statement than
`s32bc`.  Past that the compiler says `the program is too large to compile`.
`sbasic` ends with `Out of memory`.

A large program is best compiled with `s32bc`, or cut in parts that `CHAIN` to
one another (section \ref{chain}).

## A running program {-}

| | |
|---|---|
| A string | 32767 characters |
| Memory for arrays, strings and, in `sbasic`, the program's text | 16 MB; more in a compiled program with `--heap-size` (section \ref{memory}) |
| Elements of one array of numbers | some 1,300,000 in those 16 MB |
| A subscript | any `LONG`, as far as memory goes |
| `GOSUB`s without their `RETURN` | 16384 |
| Calls within calls | 10,000 at least, and more when compiled |
| Files open at once | 125, numbered 1 to 255 |
| The record of a random file | 32767 bytes |
| An event's keys, `KEY(n)` | 15 to 25 free for the program (section \ref{key-traps}) |

A QBasic program has some 2,000 bytes of stack, if `CLEAR` does not ask for
more, and that is a few hundred `GOSUB`s or calls.  Here 16 MB are set aside
for it.  More calls than that, or more `GOSUB`s than the table says, end the
program with `Out of stack space`; no handler gets that error.

An array element takes more memory than its type has bytes, so an array of
`INTEGER`s is as large as one of `DOUBLE`s.

Error 67, `Too many files`, is for one file more than 125.

The ranges of the numbers are in section \ref{types}, those of the screen modes
in section \ref{screen-modes}, and the error numbers in section
\ref{error-numbers}.

## What is not there {-}

SLOW BASIC leaves out what was the PC's own: machine code, other programs run
by `SHELL`, device drivers, and the parts of the memory and the ports that
chapter 14 does not list.  Each chapter ends with its own differences from
QBasic, and section \ref{differences} has those that matter most.
