# Appendix A: Limits {-}

pli runs on the host, and most of its tables grow as a program needs
them: a procedure of tens of thousands of statements compiles.  The
limits below are the fixed ones, each with the message pli gives when
a program passes it, an error that names the line.  The standard's
own limits, G 1.5.2 item 1, are in appendix B.

## The source {-}

| | |
|---|---|
| A name | any length, all of it significant |
| An external name | any length; the assembler and linker take it whole |
| A string constant, or a string's length | 32767 characters |
| A picture | 128 characters, its repetition factors expanded |
| Procedures in one compilation, internal ones included | 1024 |
| `%INCLUDE` | nested 16 deep |
| A preprocessor reference's arguments | 64 |
| Preprocessor `%DO` groups | nested 64 deep |

## Declarations {-}

| | |
|---|---|
| Dimensions of an array | 15 |
| Levels of a structure | 64 |
| Members of a structure with REFER | 1023 |
| Names in one qualified reference, `A.B.C` | 16 |
| Ranges in one DEFAULT RANGE | 32 |
| Elements of a LABEL array set by label prefixes | 65536 |
| Precision | FIXED BINARY 31, FIXED DECIMAL 15, FLOAT BINARY 53, FLOAT DECIMAL 16 |
| Scale factor | -128 to 127 |

## Statements {-}

| | |
|---|---|
| A call's arguments | 63 to an external procedure, 62 to an internal one, whose link to the block around it takes a word; fewer with array arguments, each of which takes two words more for each dimension |
| Targets of one assignment, `A, B, C = 0` | 64 |
| DO groups and blocks | nested 256 deep |
| Specifications in one DO, `DO I = 1 TO 5, 7, 10 TO 20` | 64 |
| Items of one format list | about 250 |
| Elements in one GET DATA list | 512 |
| Events in one WAIT | 64 |

A call with too many arguments is best given a structure instead, or
the arrays its callee needs passed whole: an array is one argument.

## A procedure's size {-}

pli's tables have no fixed size for a procedure's statements,
variables, labels or constants.  What limits a large procedure is time
and reach.  Measured with procedures of one shape each, the shapes of
PLI370's own measurement, compiled, assembled and linked by compile.sh
(seconds, on an Apple M5 Max):

| A procedure of n | 2,000 | 10,000 | 20,000 |
|---|---:|---:|---:|
| scalar assignments, a new variable each | 0.0 | 0.0 | 0.1 |
| array assignments, constant subscripts | 0.0 | 0.1 | 0.1 |
| labelled statements | 0.0 | 0.1 | 0.3 |
| `IF` statements | 0.1 | 1.4 | 5.6 |
| `PUT SKIP LIST` statements | 0.5 | 8.6 | does not link |
| FIXED DECIMAL assignments, `P = Q * 1.5 + P` | 0.3 | 6.1 | does not link |

Time grows as the square of the calls in one run of straight-line
code: the register allocator, splitting each value's life around each
call, looks at every instruction after it.  A PUT statement and a
decimal assignment are calls of the run time.

Reach is the machine's: a call, JAL, reaches 1 MB either way, and the
linker puts the veneers that reach further between compilations, not
inside one.  A compilation of more than about 2 MB of code, as 20,000
PUT statements make, has calls in its middle that reach neither the
run time nor a veneer, and the link fails with `JAL offset out of
range`.

A procedure too large either way is best split into procedures, and
those into separate compilations (section 2.2).

## A running program {-}

| | |
|---|---|
| Each block's AUTOMATIC storage and the frames of the procedures it calls, together | the stack, 16 MB (section 14.4) |
| ALLOCATE's generations, areas so allocated, open record datasets, the run time's own needs | the heap, 16 MB unless `--heap-size` says otherwise (section 2.4) |
| A record dataset | held in storage while its file is open: the heap (section 10.2) |
| A PRINT file's line | LINESIZE, 120 by default |
| A record | the variable read or written, any length the storage holds |
| A reply to DISPLAY | 126 characters |
| A DISPLAY message | 72 characters, the rest cut |
| The program's arguments, as its parameter | 32767 characters |
