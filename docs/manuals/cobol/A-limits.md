# Appendix A: Limits

Two kinds of limit bound a program: the language's, which each
edition of the standard sets and s32-cobc holds a program to, and the
implementation's, the sizes of the compiler's and libcob's own tables.
A program past one of the language's limits is refused, with the rule
it breaks named.  A program past one of the implementation's is
refused too where the compiler can see it, with the words "an
implementation limit" or the number; past one only the run can see, it
ends with a run-time error (chapter 18).

## The language

| | COBOL 85 | 2002 | 2014 | 2023 |
|---|---|---|---|---|
| characters in a COBOL word | 30 | 31 | 31 | 63 |
| digits in a numeric item or literal | 18 | 31 | 31 | 31 |
| characters in a PICTURE string | 30 | 50 | 63 | 63 |
| positions in an alphanumeric or national literal | 160 | 160 | 8,191 | 8,191 |
| levels of OCCURS within one another | 7 | 7 | 7 | 7 |

A word up to 63 characters is taken in every edition, and a literal
up to 8,191 positions, with a note under `-warn-extensions` where the
edition allows less: these are the limits programs most often pass,
and other compilers take them.  An arithmetic statement's operands may
come to more digits than an item holds; chapter 8 says how a value is
held while it is computed.

## The compiler

| What | Limit |
|---|---|
| data items in one compilation | 1,048,576 |
| qualifiers of one name | 64 |
| programs nested within one another | 8 deep |
| in-line `PERFORM`s nested within one another | 64 deep |
| `VARYING` and `AFTER` phrases of one `PERFORM` | 8 |
| arguments of a `CALL` | 16 |
| `USING` items of a program | 32; of a function, 16 |
| arguments of an intrinsic function | 16; `CONCAT` 64; `SUBSTITUTE` 32 pairs |
| phrases of one `INSPECT` | 32 |
| user-defined functions in a run | 128 |
| `EC-USER` exception names | 64 |
| `>>DEFINE` compilation variables | 256 |
| control levels of a report | 8 |
| operands of one `SUM` | 8 |
| screen groups within one another | 16 deep |
| `ALTERNATE RECORD KEY`s of a file | 16 |
| parts of a split key | 16 |
| the capacity of an `OCCURS DYNAMIC` table | 16,777,215 |
| elements given values by one table's `VALUE` clause | 16,777,216 |
| positions of a national-edited item | 255 |

A Report Writer `LINE`, `NEXT GROUP` or `PAGE LIMIT` integer has at
most three digits, as COBOL 85 has it, in every edition.

## The run time

| What | Limit |
|---|---|
| programs in one executable | 256 |
| `EXTERNAL` items in a run | 128 |
| `EXTERNAL` files in a run | 64 |
| files open with sharing in a run | 64 |
| bytes of a `RECORD KEY` | 1 to 255 |
| the value of an alphanumeric function | 8,192 bytes |
| string arguments of one function call | 64, of 16,384 bytes together |
| characters of a numeric national item | 256 |
| columns of a report line | 512 |
| columns of a screen field | 512 |

## Memory

A program's data, every item of its WORKING-STORAGE and FILE SECTION,
is in the executable, with a second copy from which `CANCEL` puts a
program back as it began.  The machine's address space is at most 2
GB, so a program's data can come to a little under 1 GB.  A program
with much data loads more slowly, being larger: 100 MB of
WORKING-STORAGE makes an executable of 200 MB.  `LOCAL-STORAGE` and
the storage `ALLOCATE` gives are in the heap of 64 MB, and a program's
calls nest in a stack of 256 KB (chapter 2).
