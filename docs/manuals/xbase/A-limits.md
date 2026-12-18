# Appendix A: Limits {-}

The interpreter keeps dBASE III PLUS's limits where a program can see
them: ten work areas, seven indexes to a table, 256 memory variables.
A compiled program keeps Clipper 5.2's where it can see them, and
where Clipper's are those of a PC's memory, they are lifted.  A limit
reached is an error, never a value dropped, and the text after each
table says which.  The one exception is dBASE III's: the interpreter
cuts a statement past 255 characters and reads the rest as a statement
of its own, as dBASE III does (chapter 3).

## The source {-}

| | Interpreted | Compiled |
|---|---|---|
| A statement, continuations joined | 255 characters; dBASE III, 254 (chapter 3) | 2,047 characters; past them the compiler refuses the statement |
| Characters of a name that count | 10, as in dBASE III and Clipper; a longer name is read and cut | 10 |
| `IF`s in one another | 1,024; dBASE III took more than 300 | 256 structures of any kind |
| Loops and `DO CASE` in one another | any number; dBASE III, 40 `DO WHILE`s | 256, with the `IF`s |
| Operators in one expression | as many as the statement holds | as many as the statement holds |
| Procedures in a file | any number; dBASE III, 32 | any number |
| Functions and procedures in a program | any number | any number |
| A `#command`'s list marker | (no preprocessor) | as many elements as the statement holds |

Past 1,024 `IF`s the interpreter gives dBASE III's error 43,
"Insufficient memory.", and passes over the `IF`; past 256 structures
the compiler refuses the program.

## The program {-}

| | Interpreted | Compiled |
|---|---|---|
| Arguments of a call, `DO ... WITH` | 128; dBASE III, as many as its line holds | 128, Clipper's |
| Parameters and `LOCAL`s of a function | any number | any number; Clipper, 255 |
| `STATIC`s of a function | any number | any number |
| Parameters of a code block | 16 | 16 |
| Variables a code block takes from its function | 128 | 128 |
| `INIT` and `EXIT` procedures | any number | any number |

A call with more than 128 arguments is the error "Too many
arguments".  A block of more than 16 parameters
is a syntax error; one that names more than 128 of its function's
variables is "Too many variables in a code block".

## A running program {-}

| | Interpreted | Compiled |
|---|---|---|
| Memory variables, `PUBLIC` and `PRIVATE` | 256, dBASE III's | 2,048, Clipper's |
| A string | any length; `SPACE()` and `REPLICATE()` make 65,535 characters at most | as memory holds |
| Elements of an array | 16,777,216 | 16,777,216; Clipper, 4,096 |
| Calls within calls | 512; dBASE III, 20 `DO`s | as the 4 MB stack holds: some thousands of calls of a small function, fewer of a large one ([chapter 7](07-procedures.md)) |
| `GET`s at once, `@ ... PROMPT`s of a menu | any number; dBASE III, some 128 `GET`s | any number |
| Keys set by `SET KEY` and `SETKEY()` | any number | any number; Clipper, 32 |
| Keys typed ahead | 4,096 | 4,096 |
| Files open at once | some 125: tables, indexes, memo files, `FOPEN()`'s, `SET ALTERNATE` | some 125 |

The 257th memory variable is dBASE III's error 22, "Out of memory
variable slots."; the 2,049th compiled, "Memory low".  A string past
65,535 from `SPACE()` or `REPLICATE()` is the interpreter's error 59
or 88 ([chapter 15](15-errors.md)); strings are joined to any length
in both.
An array too large is "Bound error: array dimension", Clipper's 1131.
Too many calls are "Call stack overflow" under the interpreter, and
Clipper's "Complexity error" compiled.  A file past the last is
DOS's error 4, "too many open files" (`FERROR()`, and the `osCode` of
a compiled program's open error).

## Tables and indexes {-}

| | Interpreted | Compiled |
|---|---|---|
| Work areas | 10, dBASE III's | 250, Clipper's; as many tables as files may be open |
| Fields of a table | 128 | 128 |
| A record | 4,000 bytes | 4,000 bytes |
| A character field | 254 in dBASE III's tables; Clipper's wider ones, to the record's 4,000 bytes, read and written whole | the same |
| A numeric field | 19 digits, the point and sign among them | 19 |
| A memo | as memory holds | as memory holds |
| Indexes of one table | 7, dBASE III's | 15, Clipper's |
| An index key | 100 characters | 100 |
| Relations from one work area | 1, dBASE III's | 8, Clipper's |
| Records a `SORT` takes, and its key | as the disk holds | as the disk holds |
| Columns of a report form | 24, and 55 expressions in all | the same |
| Lines of a label | 16 | 16 |

An eighth index is dBASE III's error 28, "Too many indices."; a
sixteenth compiled is DBFNTX/1027, "Limit exceeded", the first fifteen
open.  A second relation in one `SET RELATION` is dBASE III's error 10,
"Syntax error."; a ninth compiled, DBFNTX/1027.  A related table's own
relations are followed in turn, as far as the chain goes.  `SORT` sorts what
fits in four megabytes in memory, then merges runs of it from the
disk.  The report form and label limits are those of the `.FRM` and
`.LBL` files, which dBASE III's own programs read.
