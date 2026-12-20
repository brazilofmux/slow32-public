# Appendix A: Limits {-}

stage08 cc keeps its tables on the heap and grows them as a program
needs, so few of its limits are numbers it was given.  What limits a
program instead is the compiler's own memory, its stack above all,
and time.  This appendix gives the limits the standard asks for and
how far past them stage08 cc was measured to go.  It then gives the
few sizes that are fixed, what limits a function's size, and last
what limits a running program.

## The standard's limits {-}

C11 5.2.4.1 asks that an implementation translate and execute a
program that reaches each of these at least once.  Each was measured
with a program of one shape, at its minimum and at 8, 64 and 512
times it, built by `s32kcc` and run.  A number is the largest tried,
or where stage08 cc failed, the largest that passed, found between.
The last column is clang for SLOW-32, measured with the same
programs, at its defaults.

| Limit | Minimum | stage08 cc | clang |
|---|---:|---|---|
| Blocks nested | 127 | 11,572 | 1,016; refused past 2,048 |
| `#if` nested | 63 | 32,256 | 32,256 |
| Declarators modifying a type: `*`, `[]`, `()` | 12 | 6,144 | 768; crashed at 6,144 |
| Declarators in parentheses, nested | 63 | 32,256 | 504; refused past 2,048 |
| Expressions in parentheses, nested | 63 | 17,482 | 504; crashed at 4,032 |
| Characters significant in an internal name or a macro's | 63 | 255, all of a name | 32,256 |
| Characters significant in an external name | 31 | 255, all of a name | 15,872 |
| External names in a translation unit | 4,095 | 262,080 | 262,080 |
| Names declared in one block | 511 | 32,704 | 32,704 |
| Macros defined at once | 4,095 | 262,080 | 262,080 |
| Parameters of a function | 127 | 1,016, and more in time | 8,128 |
| Arguments of a call | 127 | 8,128 | 8,128 |
| Parameters of a macro | 127 | 65,024 | 65,024 |
| Arguments of a macro's call | 127 | 65,024 | 65,024 |
| Characters in a logical line | 4,095 | 226,248 | 227,143; crashed at 262,080 |
| Characters in a string literal | 4,095 | 2,096,640 | 2,096,640 |
| Bytes in an object | 65,535 | 134,215,680 | 134,215,680 |
| `#include` nested | 15 | 7,680 | 199 |
| `case` labels of a `switch` | 1,023 | 8,184 | 65,472 |
| Members of a structure or union | 1,023 | 65,472 | 65,472 |
| Constants of an enumeration | 1,023 | 65,472 | 65,472 |
| Structure definitions nested in a structure's | 63 | 15,084 | 504; crashed at 4,032 |

A name has 255 characters at most, and all of them are significant.
A longer one is refused, wherever it is:

```
x.c:2: error: identifier longer than 255 characters
```

The logical line was one declaration, `int sum = 1 + 1 + ... ;`, and
its limit is that of the nesting below: a chain of binary operators is
nested as deep as it is long.  The bytes in an object were those of a
static array, and the `switch` was a function of `case` labels that
each return a value.  The parameters and the `switch` stop for
reasons that the next sections give.  The objects that a running program may have
are those its memory holds (chapter 18).

## The fixed sizes {-}

| | |
|---|---|
| A name, an identifier or a macro's | 255 characters |
| A file's name, with its directory | 511 characters |
| The arguments of macros in one `#if` | 1 MB |

A file name that is longer, of the source, of an `#include`d file
or in `#line`, is refused:

```
s12cc: source file name too long: ...
x.c:3: error: #include path too long: ...
x.c:3: error: #line file name longer than 511 characters
```

`#if` arguments that are larger are refused too, with a message that
begins `error: macro arguments in #if past 1MB`.

Every other table grows: the macros, the names and types, the
functions, their blocks, instructions and labels, the string
literals, the included files.  The address space stage08 cc runs in
is 1 GB, and its tables use what they need of it.  SQLite's
amalgamation, 265,876 lines, compiles in it.

## Nesting and the compiler's stack {-}

stage08 cc parses and translates nested constructs by recursion, on a
stack of 16 MB.  Blocks, parentheses, structure definitions and
chains of operators each use some of it at each level, and the
measured limits above are where it runs out.  Past them the compiler
stops with a memory fault, exit status 139, and the message is the
engine's, not the compiler's:

```
DBT: Memory fault at PC=0x0001AE68, addr=0x3EFFBE5C
```

No program that a person writes nests so deep.  A program that
another program writes may: a long chain of `+` or `||` is the usual
way, and it is best split into statements.

## A function's size {-}

The register allocator's time grows with the cube of the number of
values that are live at once, and a function's parameters are all
live at its start.  A function that uses all of its parameters at
once, compiled on an Apple M5 Max:

| Parameters | 1,016 | 2,032 | 4,064 |
|---|---:|---:|---:|
| Seconds | 5.6 | 46 | 506 |

A function whose values are live a few at a time does not take that
time, whatever its size.

A jump or a call reaches 1 MB either way.  The linker puts what
reaches further between compilations, not inside one, so a file whose
code jumps further than that does not assemble:

```
s32-as: jal offset out of range (+/-1MB): .L22523
```

The `switch` of 65,472 labels above was so: its function's code was
longer than 1 MB.  A function that large is best split, and a file
whose code is past 1 MB is best split into files.

## A running program {-}

A program's limits are those of the memory it was linked with
(chapter 18): an address space of 256 MB, and up to 2 GB with
`s32-ld --mem-size`; a heap of 64 MB from the kit, and another size
with `--heap-size`; a stack of 1 MB, and another with `--stack-size`.
Its recursion goes as deep as the stack holds frames, and a call past
that faults, as chapter 18 shows.  The numbers that its types hold are
in `<limits.h>` and `<stdint.h>` (chapter 5) and `<float.h>`
(chapter 14).
