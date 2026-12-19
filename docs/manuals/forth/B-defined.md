# Appendix B: What the Standard Leaves Open {-}

The standard leaves some things to the implementation, and asks that
each be written down: the implementation-defined options, and what a
system does at each ambiguous condition, where a program has done
what the standard gives no meaning (sections 4.1 and x.4.1 of each
word set).  This appendix gives the kernel's answers, word set by
word set.  Where a chapter says more, it is named.  forthc's are in
chapter 21.

An ambiguous condition here comes to one of four ends:

- an exception, a `THROW` of the standard's code for it, which
  `CATCH` can take; uncaught, the kernel says `Error n: text` (or the
  name, `NAME ?`, for -13) and reads on, with exit status 1 at the end
  off a terminal (chapter 10);
- a stop: the engine stops the program at a read or write outside its
  memory, or a write to the read-only part, and says so, exit status
  139 (appendix A);
- a result, the one the machine gives, with no error;
- nothing: the condition passes with no effect.

Each item below says which.

## The core word set {-}

### Implementation-defined options {-}

| | |
|---|---|
| Aligned addresses | 4 for a cell; but any address may be read or written, aligned or not |
| Character-aligned addresses | any |
| `EMIT` of a non-graphic character | the byte, written as it is |
| The character set | bytes, ASCII, and UTF-8 for the rest (chapter 18) |
| `ACCEPT`'s editing | none of its own: on a terminal, the terminal's; off one, the bytes as they come, a backspace among them |
| After `ACCEPT` | nothing written: the line's end is not echoed |
| Names matched | without regard to case for a to z; other characters, those of UTF-8 too, as they are |
| A control character as a delimiter | every control character delimits where a space does |
| The control-flow stack | the data stack; an orig or a dest is one cell, an address; `:` leaves nothing there, `:NONAME` its xt (chapter 7) |
| Digits past 35 | none: `BASE` above 36 takes no letters past Z |
| `ABORT"` | the message, uncaught; -2 to `CATCH` (chapter 10) |
| The input line's end | LF; a CR before it is not part of the line |
| A counted string | 255 characters, and `WORD`'s the same |
| A parsed string | the line, 4,096 characters |
| A definition's name | 31 characters |
| `ENVIRONMENT?`'s string | any length; one it does not know is false |
| The user input device | standard input; the output device, standard output |
| Compiling | indirect-threaded code in the dictionary (chapter 1) |
| An address unit | 8 bits; a cell 4 of them, a character 1 |
| Numbers | two's complement; a cell -2^31 to 2^31-1 or 0 to 2^32-1, a double the same to 2^63 and 2^64 (appendix A) |
| Read-only data | none of the dictionary; the kernel's code and constant tables are |
| `WORD`'s buffer | 255 characters, past it cut short |
| The terminal input buffer | 4,096 characters |
| Pictured output | 128 characters |
| `PAD` | 128 characters |
| The prompt | `ok> `, on a terminal only (chapter 2) |
| Division | symmetric, toward zero (chapter 4) |
| `STATE` when true | 1 |
| Arithmetic overflow | the result modulo 2^32 (2^64 for doubles), with no error |
| A definition found after `DOES>` | no: as in `:`, only after `;` |

### Ambiguous conditions {-}

| | |
|---|---|
| A name neither a word nor a number | -13, said `NAME ?` |
| A name too long | -19 |
| Memory not a program's | a read of the code or the kernel's tables gives what is there; a write there, or any access outside memory, stops |
| An argument of the wrong type | the bits, used as the type the word wants |
| `'` or `FIND` of a word with no interpretation | its xt; run, it does what it does in a definition |
| Division by zero | -10, from every dividing word |
| A stack too deep | the data stack stops; the return stack runs into the data stack first (appendix A) |
| Room for loop parameters | as the return stack |
| A full dictionary | -8 |
| A compile-only word interpreted | -14, said `NAME is compile-only` |
| Changing the input buffer or a string literal | done: both are ordinary memory, and a literal changed stays changed |
| Pictured output too long | -17 |
| A parsed string too long | -18 |
| A result out of range | `*`, `+` and the like wrap; the dividing words are -11, and `-2147483648 -1 /` too |
| An empty stack read | -4, said between words; reading the return stack past its start stops |
| A name missing at the end of the line | -16 |
| `>IN` past the buffer | the rest of the line is skipped |
| `RECURSE` after `DOES>` | compiles a call of the definition `DOES>` is in |
| `RESTORE-INPUT` of another source | true: it is refused |
| Misaligned data | read and written as aligned |
| `PICK` and `ROLL` short of items | -4 |
| Loop parameters missing | `I`, `J` and `LEAVE` outside a definition are -14; in one with no loop, what the return stack holds |
| `IMMEDIATE` after `:NONAME` | nothing: the newest named word is left as it was |
| `TO` of a word not a value | -32 |
| `'`, `POSTPONE`, `[']` of no word | -13 |
| `DO` with arguments of two types | as numbers |
| `POSTPONE TO` and the like | compiled; run, they read the name then |
| `WORD`'s string too long | cut short at 255 |
| `LSHIFT`, `RSHIFT` by 32 or more | the shift is taken modulo 32 |
| `>BODY` of a word not `CREATE`d | the address two cells past its xt |
| `DOES>` when the newest word was not `CREATE`d | no error: that word runs the code after `DOES>` from then on, and a colon definition's first compiled cell is lost |
| `#`, `HOLD`, `SIGN` outside `<#` `#>` | `HOLD` writes where a stale pointer says; before any `<#`, a stop |
| A `DEFER` not yet given an action | -2, `deferred word not set` |
| `IS` or `ACTION-OF` of a word not a `DEFER` | -32 |
| `\x` with no hex digits after it | a 0 for the missing digits, and the characters as they come |
| `\` before another character | the character, the `\` dropped |

## The other word sets {-}

### Block (7.4.1) {-}

| | |
|---|---|
| `LIST` | 16 lines of 64 characters, each after its number |
| `\` in a block | to the end of the 64-character line |
| A block not read or written | -33, -34 |
| An invalid block number | -35, for 0 and below |
| `BLK` changed by the program | nothing: the interpreter reads on from its source |
| `UPDATE` with no current buffer | nothing |
| Blocks available | as many as the file system allows; the file is `blocks.fb` unless `OPEN-BLOCKS` names another (chapter 13) |

### Double-Number (8.4.1) {-}

`D>S` of a double outside a cell's range gives its low cell.

### Exception (9.4.1) {-}

The kernel uses the standard's codes, -1 to -79 (9.3.1), and no code
of its own: an uncaught one is reported with the standard's name for
it, `Error -10: division by zero`.  Any other code is a program's,
reported as `Error n` (chapter 10).

### Facility (10.4.1) {-}

| | |
|---|---|
| `EKEY`'s encoding | a character as itself; another key as one of the `K-` names, with `K-SHIFT-MASK`, `K-CTRL-MASK` or `K-ALT-MASK` ORed in, and `$40000000` for a key with no name (chapter 14) |
| The clock | `MS` waits at least the milliseconds asked, as the host's sleep gives them; `TIME&DATE` counts seconds |
| `AT-XY` and `PAGE` with no terminal | the escape sequence is written all the same |
| A `BEGIN-STRUCTURE` name run before `END-STRUCTURE` | it gives 0 |

### File-Access (11.4.1) {-}

| | |
|---|---|
| `R/O`, `W/O`, `R/W` | the host's read, write and update; `BIN` changes nothing |
| File exceptions | an ior, the standard's code for what failed: -69 for `OPEN-FILE`, -62 for `CLOSE-FILE`, -70 for `READ-FILE` (chapter 12) |
| A line's end | LF; a CR before it is not part of the line, a CR alone is |
| A file's name | the host's path, from the current directory; `INCLUDED` looks beside the including file first |
| `FILE-STATUS` | the host's mode bits, and ior 0 |
| After an exception in `INCLUDED` | the rest of the file, and of the line that included it, is not read; the source is the one before it |
| Files one inside another | 8 |
| A line | 4,096 characters |
| Blocks in files | block u is the 1,024 characters at (u-1) times 1,024 |
| `S"` buffers | four of 255 characters |
| Positioning outside the file | allowed; a read there gives 0 characters |
| Reading what was not written | 0 characters at the end, zeros in a hole |
| An invalid fileid | an ior, -70 or -62, for the word |
| A file that cannot be opened by `INCLUDED` | -69 |
| `SOURCE-ID` while `BLK` is not zero | 0 |
| `REQUIRED` of a file being included | it is not read again |
| The same file by two names, through `..` or a link | read once |

### Floating-Point (12.4.1) {-}

| | |
|---|---|
| Floats | IEEE 754 double precision, 8 characters, rounded to nearest, ties to even |
| The float stack | its own, 1,024 floats |
| `REPRESENT` of an infinity or NaN | `inf` or `nan` in the buffer, and flag2 false |
| A misaligned float address | read and written as aligned |
| A result out of range, division by zero, a domain error | IEEE's: an infinity, a NaN, with no error; `F.` writes them `inf`, `-inf`, `nan` |
| `F.` and the like in a base not ten | in decimal |
| `FATAN2` of 0 and 0 | 0 |
| `D>F` of a double a float cannot hold | rounded to nearest |
| `SF!` of a float too large | an infinity |
| `F>D` and `F>S` out of range | the largest of the type with the float's sign; of a NaN, 0 |

### Locals (13.4.1) {-}

| | |
|---|---|
| Locals in a definition | 64; past them -8 |
| A local named outside its definition | -13 |
| A local's name ending in `:`, `[` or `^`, or of one character | taken as written |
| `{:` and `:}` on two lines | -16, at the line's end |
| `{:` twice in a word | both lists are locals |

### Programming-Tools (15.4.1) {-}

| | |
|---|---|
| `CODE` and `;CODE` | the assembler words until `END-CODE` (chapter 19) |
| `ASSEMBLER` and `EDITOR` | word lists, put first in the search order |
| `SEE` | decompiled from the threaded code (chapter 19) |
| `FORGET` of the compilation word list itself | no error: the compilation word list is left naming the space forgotten |
| `CS-PICK`, `CS-ROLL` short of items | -4 |
| `FORGET` or `SYNONYM` of no word | -13 |
| `;CODE` when the newest word was not `CREATE`d | as `DOES>`: that word runs the machine code from then on |
| `[IF]` with no `[THEN]` before the end | the skipping ends with the input |
| `IMMEDIATE` after `SYNONYM` | the synonym is made immediate |
| `NR>` of what `N>R` did not store | what the return stack holds, which may stop |
| Adding to a word list in `TRAVERSE-WORDLIST` | a word added during the walk is not seen |

### Search-Order (16.4.1) {-}

| | |
|---|---|
| The search order | 8 word lists; a ninth is -49 |
| The minimum order | `FORTH-WORDLIST` alone, as `ONLY` leaves it |
| The compilation word list changed in a definition | the definition goes in the list it began in |
| `PREVIOUS` with one list | the order is empty, and finds nothing until the input ends |

### String (17.4.1) {-}

| | |
|---|---|
| `REPLACES` that cannot be made | -59, its memory not allocated |
| `%` in a substitution's name | taken as written |
| `SUBSTITUTE`'s result too long | as much as fits, and n -78 |
| The same buffer in and out | done, as `MOVE` would |

### Extended-Character (18.4.1) {-}

| | |
|---|---|
| Bytes that are not UTF-8 | one character a byte (chapter 18) |
| A code point past `$10FFFF`, or a surrogate | encoded as UTF-8 would were it allowed |
| `XHOLD` outside `<#` `#>` | as `HOLD` |
