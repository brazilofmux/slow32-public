# Appendix A: Limits {-}

The kernel's sizes are fixed when it is built (forth/kernel.s, and the
prelude's constants).  The figures below were measured; where the
kernel answers `ENVIRONMENT?` for one, it gives the same.  At most
limits the kernel throws the standard's code, named after each; at the
end of the stacks it cannot, and what happens there is said too.

```{.forth .run .unlike}
: .ENV ( c-addr u -- )  ENVIRONMENT? IF . ELSE ." none " THEN ;
S" STACK-CELLS" .ENV  S" RETURN-STACK-CELLS" .ENV
S" /PAD" .ENV  S" /HOLD" .ENV  S" #LOCALS" .ENV  S" WORDLISTS" .ENV
CR
```

```{.output}
2048 2048 128 128 64 8 
```

(gforth's figures are its own.)

## Numbers {-}

| | |
|---|---|
| A cell | 32 bits: -2,147,483,648 to 2,147,483,647, or 0 to 4,294,967,295 |
| A double | 64 bits, two cells |
| A character, and the address unit | 8 bits |
| An extended character | any Unicode scalar value, to $10FFFF, in UTF-8 (chapter 18) |
| A float | IEEE 754 double precision, a float a stack entry (chapter 17) |
| Division | symmetric: `FLOORED` is false (chapter 4) |

## The text of a program {-}

| | |
|---|---|
| A line, from the terminal or a file | 4,096 characters; a longer line is read as two, the rest of it a line of its own |
| A name | 31 characters; a longer one is -19 |
| `S"` and `S\"` interpreted | 255 characters, -18 past them; four buffers, the fifth string taking the first's |
| `S"`, `S\"` and `."` compiled | as long as the line |
| `C"` | 255 characters, -18 past them |
| `WORD`'s string | 255 characters |
| Control structures, one inside another | 1,024; the next is -52 |
| Files included one inside another | 8; the ninth is -37 |

## Data {-}

| | |
|---|---|
| The dictionary | 2 MB, some 1,900,000 bytes left after the prelude (`UNUSED`); past it -8 |
| `PAD` | 128 characters |
| Pictured output | 128 characters; past them -17 |
| Locals in a definition | 64; past them -8, their table full |
| Word lists | as many as the dictionary holds |
| The search order | 8 word lists; a ninth is -49 |
| `ALLOCATE`'s heap | 32 MB, less what is allocated; an allocation that does not fit gives ior -59 |
| Files open at once | 124, besides the standard input, output and error and the file being included |
| Block buffers | 8 of 1,024 characters; block numbers from 1 (0 is -35) as far as the file system allows |

## A running program {-}

| | |
|---|---|
| The data stack | 2,048 cells, and 32 more the interpreter keeps for its own work between words |
| The return stack | 2,048 cells, and 32 more for the interpreter |
| The floating-point stack | 1,024 floats; past them -44 |
| Calls one inside another | up to 2,048, a cell each |
| `CATCH`es one inside another | some 130: each holds ten cells of the return stack, and its call more |

The data stack is the first thing in the kernel's data, after the
read-only part of memory.  A push past its 2,080 cells writes there,
and the engine stops the program at that write, with nothing changed:
`Error: Write out of bounds or to protected memory`, and exit status
139.  The return stack follows the data stack, and past its end runs
into it: a program that calls too deep changes the oldest cells of
its data stack, and goes on, or halts with no message when it returns
through what it changed; past both stacks, the engine stops it.  An
underflow of the data stack is -4, said between words.

## forthc {-}

| | |
|---|---|
| A program | 131,072 characters, `prelude-fc.fth`'s 3,248 among them |
| Its assembly | 262,144 characters; the top-level statements' 65,536 of them |
| Its data, as assembly text | 32,768 characters |
| Names | 8,192 characters of table, each name its length and 6; the prelude's take 691 |
| A word as written | 63 characters |
| `S"` and `."` | 255 characters |
| Control structures, one inside another | 32 |
| A `CODE` word | 4,096 instructions |
| The data and return stacks | 4,096 cells each, not checked (chapter 21) |

Past any but the last, forthc refuses the program and says which.
