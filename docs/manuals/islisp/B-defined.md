# Appendix B: What the Standard Leaves to islisp {-}

The standard leaves some answers to the implementation: it calls them
implementation defined, where the implementation must choose and may
say what it chose, and implementation dependent, where it need not
say.  It also says where "the consequences are undefined", and there
a program must not go.  This appendix says what `islisp` does in each
case, with the chapter that has more.  A program meant to run on
another ISLISP too should rest on none of it.

## Preparing and running a program {-}

| Question | In `islisp` |
|---|---|
| How a text is prepared for execution (§12) | it is not prepared: each top-level form is read, then evaluated, one at a time (chapter 2) |
| When macros are expanded (§12, §16) | when the form that uses one is evaluated, each time: a macro defined again changes the calls evaluated after (chapter 8) |
| When a violation is found (§9) | when the form is evaluated, as a `<program-error>` naming the form; a form never evaluated is never checked (chapter 14) |
| A defining form not at top level (§12.8) | taken, inside any form (chapter 5) |
| The order arguments are evaluated in | left to right |
| A literal object changed (undefined) | it is changed: literals are not read-only; a constant's value is (chapter 5) |
| An error with no handler (§9.1, §29.2) | a report on the standard error, then the exit status 1; at the read-eval-print loop, the next form (chapters 2, 14) |
| The text of an error's report (§9) | `Error:`, the condition's class, what `report-condition` writes, and the file and line of the top-level form (chapter 14) |

## Objects and their identity {-}

| Question | In `islisp` |
|---|---|
| `eq` of two numbers | `t` for two equal integers of the same value, and for two floats that are `eql` |
| `eq` of two characters | `t` for the same character: `(eq #\space #\Space)` is `t` |
| `eq` and `eql` of two literal lists or strings that print alike | `nil`: each literal is an object of its own |
| `nreverse` | reuses the conses of its argument, which is left as the last of them: `(a b)` becomes `(a)` |
| The names `gensym` makes | `#:G1`, `#:G2` and on (chapter 9) |
| A symbol's name as read | in upper case unless written between bars (chapter 3) |

## Numbers {-}

| Question | In `islisp` |
|---|---|
| The integers | of any size; those from -2^30 to 2^30-1 are kept in the word, the others in the heap, and a program sees no difference (chapter 10) |
| The floats (§19.2) | IEEE 754 doubles; `*most-positive-float*` is 1.7976931348623157e308 |
| Negative zero | none: `-0.0` is `0.0` (chapter 10) |
| `max` and `min` of equal numbers, one an integer | the first of them: `(max 2 2.0)` is `2`, `(max 2.0 2)` is `2.0` |
| `exp`, `log`, `sin` and the like of an integer whose answer is an integer | a float: `(exp 0)` is `1.0`; but `sqrt` of a square is an integer, `(sqrt 4)` is `2` |
| `quotient` of two integers | an integer when it divides exactly, a float otherwise |
| How a float is written | the fewest digits that read back as the same float, with a point; with an exponent from 1.0e16 up and below 0.0001: `1.0e16`, `1.0e-5` (chapter 10) |

## Characters and strings {-}

| Question | In `islisp` |
|---|---|
| The characters | Unicode scalar values, read and written as UTF-8 (chapter 9) |
| Their order: `char<` and `string<` | by code point: `(char< #\a #\A)` is `nil`, `(char< #\* #\a)` is `t` |
| Names of characters | `#\space`, `#\newline` and the rest of chapter 3, in any case |

## Streams and files {-}

| Question | In `islisp` |
|---|---|
| What `close` gives | `nil`; closing a stream again does nothing; the standard streams can be closed |
| The element classes (§26.1) | `(class <character>)` and 8; any other is a `<domain-error>` (chapter 13) |
| The order of bits in a byte | the byte as the file holds it: `read-byte` of `"hello"` gives 104, 101, 108, 108, 111 |
| A file position | a count of bytes from 0, for a character stream too (chapter 13) |
| A file name | the host's, as it is written, relative to the directory `islisp` was started in |
| Files open at once | 125 (appendix A) |

## Conditions {-}

| Question | In `islisp` |
|---|---|
| The condition classes (§10) | built-in: `create` makes instances of `<error>` and the classes under it, and no class can be defined under them (chapters 4, 14) |
| A handler that returns (undefined, §29.2) | from a continuable condition: the condition is continued with its value; from one that is not: reported, and the program ends (chapter 14) |
| The string for a continuable condition signalled with `t` | `"Continue with no special action."` |
| `continue-condition` of a condition that is not continuable (undefined) | an `<error>` |
| A store full: heap, stack, arguments, dynamic bindings | a `<storage-exhausted>` (appendix A) |

## Time {-}

| Question | In `islisp` |
|---|---|
| The internal time units | microseconds: `internal-time-units-per-second` is 1000000 |
| What the run time counts | the processor time of the process running `islisp`; on SLOW-32 that of the emulator (chapter 15) |
| The base of the real time | a clock no one sets, from a starting point of its own (chapter 15) |
| Whether the universal time is right | the host's clock is taken as it is; no error is signalled |

## What the standard does not have {-}

`islisp` adds eight functions of Easy-ISLisp's, so that its programs
and its test suite run: `line-argument`, `load`, `import`, `exit`,
`sleep`, `eval`, `gc` and `system` (chapter 15).  A program that uses
none of them, and none of the answers above, runs the same on any
ISLISP.
