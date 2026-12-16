# Appendix A: Limits {-}

p7 keeps its tables at fixed sizes, set well above what programs need.
This appendix gives the sizes, then what limits a running program.  A
program that passes a limit of the compiler is refused, with a message
that names the line.

A Turbo program shares the tables with the interfaces of the units that
it uses.  Each unit is compiled by itself and has tables of its own.

## The source {-}

| | |
|---|---|
| A line | any length |
| A name | 250 characters, all of them significant |
| A string constant | 1024 characters; a Turbo `string` holds 255 |
| A set's elements | 0 to 255 |
| Names that are known at one place, the fields of records not counted | 8000 |
| The characters of those names together, and of the string constants | 200000 |
| Real constants | 4000 |
| `{$I name}` | nested 15 deep; 200 different files |

## Declarations {-}

| | |
|---|---|
| Types, those without a name included | 4000 |
| Fields of records, and fields and methods of objects, together | 8000 |
| Pointer types that name a type not declared yet, in one `type` part | 200 |
| A type's size | 16 MB |
| An array's dimensions; records in records | any number |
| Parameters of a routine | 64, and of all routines together 8000 |
| Program parameters, without `input` and `output` | 32 |
| Labels that are known at one place | 1000 |
| Routines in routines | nested 62 deep |
| Units, with those that they use | 32 |
| `pchar` strings in one typed constant | 2000 |

The predefined names and types take some of the first two.  The size of
a type is as it is stored: an `integer` is 4 bytes in ISO Pascal, and so
is a `char` in an array that is not `packed`.  So 16 MB are an array of
4194304 integers.  A program can have many of them.

## Statements {-}

| | |
|---|---|
| `with` | nested 32 deep, each record of one `with` counted |
| `while` and `repeat`, with `for` | nested 64 deep |
| `for` | nested 13 deep; up to 16, if what is inside is simple |
| Constants of one `case`, with those of the `case`s around it | 4000 |
| `goto`s to labels that come later, in one routine | 1000 |
| Statement sequences in a program: each `begin`, `then`, `else`, branch or loop body | 200000 |
| `if`, `begin` | nested any depth, as far as p7's own stack goes: thousands |
| An expression | any length; parentheses nested as `if` |

One routine can have 1 MB of instructions, which is as far as a call
reaches.  That is some 60,000 short assignments.  The program as a whole
can be larger, as the linker helps calls between routines, but not
those inside one.  Past the limit p7 compiles the program, and the
linker reports relocation errors.  Such a routine is best split.

## A running program {-}

| | |
|---|---|
| The program's own variables | 2 GB with everything else, the address space of SLOW-32 |
| The variables of all the calls that are active | 60 MB |
| The heap | 16 MB, unless `--heap-size` says otherwise (section 2.6) |
| Files open at once | 125 |
| A line of a text file | any length |
| A Turbo file's name | 255 characters, as any `string` |
| The screen of the unit Crt | 80 columns, 25 rows |

A file more than 125 is `cannot open the file` in ISO Pascal, and error
5 in Turbo Pascal.

## What p7 does not take {-}

Level 1 of ISO 7185 is complete.  Of Turbo Pascal, p7 leaves out what
was the PC's: section 11.9 has the list, and chapter 14 says what is
missing of the units.  Two units whose implementations use each other
are refused as well, with `units use each other`.
