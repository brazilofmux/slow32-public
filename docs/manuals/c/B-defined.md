# Appendix B: What the Standard Leaves to the Implementation {-}

C11 leaves some behaviour to each implementation, and asks it to say
what it does: the implementation-defined behaviour that annex J.3
lists, and the locale-specific behaviour of J.4.  This appendix gives
stage08 cc's answers and its kit's library's, in J.3's order and in
its words.  A chapter that says more is named.

clang for SLOW-32 and its library (`runtime/`) give the same answers,
since stage08 makes clang's choices, except where a row says
otherwise.  Some of these choices have a reason: a program whose
behaviour depends on one may get it wrong only on another machine.
The rows were checked by programs run on both.

## Translation (J.3.1) {-}

| | |
|---|---|
| How a diagnostic is identified | a line `file:line: error: message` or `file:line: warning: message` on standard error, most followed by the source line after `  | `.  An error ends the compilation with exit status 1; a warning does not (chapter 2) |
| White space other than new-line, in phase 3 | kept as it is.  No program can tell: `#` makes one space of any white space between tokens (6.10.3.2p2) |

## Environment (J.3.2) {-}

| | |
|---|---|
| Source characters | the source is read as UTF-8.  A character past ASCII may be in a comment, a character constant or a string literal; in a name only as a universal character name (chapter 3).  A carriage return before a new-line is white space |
| The function called at start-up in a freestanding environment, and the effect of its end | none: the implementation is hosted (`__STDC_HOSTED__` is 1), and a program begins at `main` |
| Another way to define `main` | `int main(int argc, char *argv[], char *envp[])`, the environment's variables in `envp` (chapter 9) |
| The strings of `argv` | `argv[0]` the program's name as the engine was given it, then the arguments that followed it there (chapter 2) |
| An interactive device | a terminal, as `isatty` says.  `stdout` is buffered by line whatever it is (chapter 11) |
| More than one thread in a freestanding environment | none is: a program has one thread, and `__STDC_NO_THREADS__` is defined |
| The signals, their meaning and their default handling | chapter 16: the six of C and POSIX's others.  `SIG_DFL` ends the program with the status a shell gives a process the signal killed, 128 and its number |
| Signals for computational exceptions besides `SIGFPE`, `SIGILL` and `SIGSEGV` | none.  No arithmetic traps, so none of those is raised by arithmetic: an integer divided by zero is -1 (chapter 16) |
| Signals ignored at start-up | none |
| The environment's names, and how to change them | the host's environment as the engine passes it; `setenv`, `putenv` and `unsetenv` change it (chapter 13) |
| How `system` runs a string | it does not: there is no command processor (chapter 13) |

## Identifiers (J.3.3) {-}

| | |
|---|---|
| Other characters in identifiers | none, not `$` either, which clang takes.  A universal character name may be in one, and is written in the assembly as `$u` and its digits; UTF-8 written in a name is refused (clang takes it, so such an external name does not link between the two; chapter 3) |
| Significant characters | all, 255 at most; a longer name is refused (appendix A) |

## Characters (J.3.4) {-}

| | |
|---|---|
| Bits in a byte | 8 |
| The execution character set | ASCII, and in the multibyte encoding UTF-8 |
| The alphabetic escapes | `\a` 7, `\b` 8, `\f` 12, `\n` 10, `\r` 13, `\t` 9, `\v` 11 |
| A `char` holding a character outside the basic set | its byte, read as a signed value: 200 is -56 |
| Plain `char` | `signed char`'s range and behaviour |
| Source characters to execution characters | ASCII to itself.  A character of UTF-8 in a narrow literal is its bytes; in a wide one, its code point |
| An integer character constant of several characters | an `int` of their bytes, the first in the high byte, with a warning: `'ab'` is 0x6162.  Past four, the last four count |
| One of a character that is not one byte | a character of UTF-8 past 127 is refused, as `\u00e9` is: a `char` cannot hold it.  A byte that begins no UTF-8 character is taken as it is, with a warning |
| A wide character constant of several characters, or of one that does not fit | refused, as clang refuses them: `L'ab'`, and `u'\U0001F600'`, past what a `char16_t` holds.  An escape must fit the constant's type (6.4.4.4p9): `u'\777'` is 511, `u'\x12345'` refused |
| The locale for a wide character constant or literal | none: its value is the character's code point, whatever the locale |
| Joining literals of different prefixes | a literal with no prefix takes the other's.  `u8` with a wide one, and `L` with `u` or `U`, are refused, as by clang (chapter 15) |
| A literal with a character outside the execution set | there is none: every Unicode character is in it.  A byte that begins no UTF-8 character is kept in a narrow literal with a warning, and refused in a `u8` or wide one, as by clang |
| `wchar_t`, `char16_t` and `char32_t` | UTF-32, UTF-16 and UTF-32.  `__STDC_UTF_16__` and `__STDC_UTF_32__` are defined; `__STDC_ISO_10646__` is not, though a `wchar_t` holds the code point in every locale (chapter 15) |

```{.c .run}
#include <limits.h>
#include <stdio.h>

int main(void)
{
    char c = (char)200;

    printf("%d %d %d\n", CHAR_MIN, c, '\xff');
    printf("%#x %#x\n", (unsigned)'ab', (unsigned)'abcd');
    printf("%u %u\n", (unsigned)u'\777', (unsigned)L'\u00e9');
    return 0;
}
```

```{.output}
-128 -56 -1
0x6162 0x61626364
511 233
```

```{.c .refuse expect="error: wide character literals may not contain multiple characters"}
#include <wchar.h>

wchar_t pair = L'ab';
```

## Integers (J.3.5) {-}

| | |
|---|---|
| Extended integer types | none |
| Signed representation | two's complement; the value with only the sign bit set is an ordinary value, `INT_MIN` |
| Extended types' ranks | none to rank |
| Converting to a signed type a value it cannot hold | the value modulo 2^N, no signal: `(short)70000` is 4464, `(int)4000000000u` is -294967296 |
| Bitwise operations on signed integers | on the two's-complement bits.  `>>` of a negative value fills with the sign: `-7 >> 1` is -4 |

## Floating point (J.3.6) {-}

| | |
|---|---|
| Accuracy of the operations and of `<math.h>` and `<complex.h>` | `+ - * /` and `sqrt` correctly rounded, IEEE 754's; the functions as chapter 14 gives them, most within an ulp |
| Accuracy of conversions to and from strings | correctly rounded both ways, at any precision (chapters 11 and 13) |
| Rounding by other values of `FLT_ROUNDS` | there are none: `FLT_ROUNDS` is 1, to nearest |
| Evaluation by negative `FLT_EVAL_METHOD` | none: it is 0, each type in its own precision |
| An integer converted to a floating type that cannot hold it | to nearest, ties to even: `(float)16777217` is 16777216, `(float)16777219` 16777220 |
| A floating value converted to a narrower one | to nearest, ties to even |
| Floating constants | the nearest representable value |
| Contraction | never: `a*b+c` is a multiply and an add, each rounded.  `#pragma STDC FP_CONTRACT` is taken and changes nothing |
| `FENV_ACCESS`'s default | off, and turning it on changes nothing: there are no flags and one rounding mode (chapter 14) |
| More exceptions, rounding modes, environments, classifications | none: `FE_ALL_EXCEPT` is 0, and `FE_TONEAREST` the one rounding mode |
| `FP_CONTRACT`'s default | off |

## Arrays and pointers (J.3.7) {-}

| | |
|---|---|
| Pointer to integer, and back | the address, 32 bits, unchanged both ways: `(int *)0x1003` is that address, and a pointer through `uintptr_t` and back compares equal |
| The difference of two pointers | a `ptrdiff_t`, an `int` |

## Hints (J.3.8) {-}

| | |
|---|---|
| `register` | changes nothing but the rule that the object's address may not be taken; at file scope it is refused |
| `inline` | changes nothing: small functions are inlined whether they say it or not, and a call to an `inline` one may stay (chapter 9) |

## Structures, unions, enumerations and bit-fields (J.3.9) {-}

| | |
|---|---|
| A plain `int` bit-field | signed: `int a : 3` set to 7 is -1 |
| Bit-field types besides `_Bool`, `signed int` and `unsigned int` | `char`, `short`, `long` and enumerations, signed or not.  Not `long long` |
| Atomic bit-fields | refused, as by clang |
| A bit-field across a unit's boundary | never: one that does not fit what is left of its unit begins the next (chapter 7).  Under `#pragma pack` it takes the next bit, across any boundary, as in clang (chapter 4) |
| The order of bit-fields in a unit | from the low-order bit up |
| Alignment of other members | their types' (chapter 5): `double` and `long long` at 4; under `#pragma pack(n)`, at most `n` |
| The integer type of an enumeration | `unsigned int` when no constant is negative, else `int` (chapter 7) |

## Qualifiers (J.3.10) {-}

What is an access to a `volatile` object: each read and each write
the program makes is a load or a store of the object's size, in the
program's order, and the compiler keeps every one; an expression
statement that names the object reads it.  A `long long` or a `double`
is two loads or stores of a word, the low one first.  A structure or
union of 64 bytes or less is read and written a word at a time, then
the bytes past the last word, from its start; a larger one by a call
of `memcpy`.  A bit-field is read as a load of its unit, and written
as a load and a store of it; under `#pragma pack` its unit is the
bytes its bits are in, and one across three or five bytes is two
units, of two or four bytes and the byte after them.

## Preprocessing directives (J.3.11) {-}

| | |
|---|---|
| Header names in `#pragma` | nowhere: no pragma takes one |
| Header names to files | the name is a path, as written: from the directories of chapter 2, or as it is if it begins with `/` |
| A character constant in `#if` and in the program | the same value |
| A negative one in `#if` | yes: `'\377'` is -1 there as in the program |
| Where `#include` looks | chapter 2: for `"name"` the including file's directory, the source's, the `-I` directories, then `selfhost/stage08/include` and `./include`; for `<name>`, the last three |
| How tokens make a header name in `#include macro` | their spellings, joined, with one space where white space was between them |
| `#include` nesting | no limit of its own; 7,680 deep were measured (appendix A) |
| `#` before a universal character name in a constant or a literal | a `\` is inserted before its `\`, as before any other: `#` of `"\u00e9"` is `"\"\\u00e9\""` |
| Pragmas other than `STDC` | `#pragma once`, and `#pragma pack` as clang has it (chapter 4); every other is taken and ignored |
| `__DATE__` and `__TIME__` | always available, from the host's clock |

## Library functions (J.3.12) {-}

| | |
|---|---|
| A freestanding program's library | none: the implementation is hosted |
| `assert`'s message | `Assertion failed: x == 2, function main, file prog.c, line 7.` on standard error, then `abort` |
| `fegetexceptflag`'s representation | an `unsigned int`, always 0: there are no flags |
| `feraiseexcept` and "inexact" | there are no flags to raise |
| Strings for `setlocale` besides `"C"` and `""` | `"POSIX"`, `"C.UTF-8"` (or `"C.utf8"`), and a string `setlocale(LC_ALL, NULL)` returned.  clang's library takes CLDR's named locales when `locales.s32o` is linked (chapter 15) |
| `float_t` and `double_t` for a negative `FLT_EVAL_METHOD` | it is 0: they are `float` and `double` |
| Domain errors besides the standard's | none |
| Results on a domain error or a pole error | a NaN on a domain error, with `errno` `EDOM`; `HUGE_VAL` with the right sign on a pole error, with `ERANGE`.  `math_errhandling` is `MATH_ERRNO` |
| On underflow | the rounded result, perhaps subnormal or zero; `errno` is left alone (chapter 14) |
| `fmod` with a second argument of zero | a domain error, a NaN |
| `remainder` with a second argument of zero | a domain error, a NaN |
| `remquo`'s quotient | its low 31 bits, with its sign |
| `remquo` with a second argument of zero | a domain error, a NaN |
| `SIG_DFL` before a handler | not restored: the handler stays, and its signal is blocked while it runs (chapter 16) |
| `NULL` | `((void *)0)` |
| A text stream's last line without a new-line | read as a line |
| Spaces before a new-line in a text stream | read back as written |
| Null characters appended to a binary stream | none |
| An append stream's first position | `"a"` at the end, `"a+"` at the start; every write goes to the end |
| A write on a text stream truncating the file | no: the rest of the file stays |
| Buffering | `stdout` by line, `stderr` none, a file fully, `BUFSIZ` 1,024 bytes (chapter 11) |
| A file of length zero | exists |
| File names | the host's paths, up to `FILENAME_MAX`, 4,096 bytes |
| A file open more than once | allowed; each stream has its own position and buffer |
| Multibyte characters in files | bytes, as written; UTF-8 when a program reads them as wide characters (chapter 15) |
| `remove` of an open file | the name goes; the open stream reads and writes on until it is closed |
| `rename` to a name that exists | the file of that name is replaced |
| An open temporary file at abnormal termination | removed: `tmpfile`'s file has no name once it is open |
| Changes of mode by `freopen(NULL, mode, stream)` | to a mode that asks no access the stream lacks, as if the file's name had been given: from its start, `"w"` emptying it; `"rb"` on `stdin`, `"wb"` on `stdout`.  A file that cannot seek goes on where it was.  Others, `"a"` and `"x"` among them, return a null pointer and leave the stream as it was |
| Infinity and NaN in `printf` | `inf`, `-inf`, `nan`, `-nan`; `INF` and `NAN` for `%F`, `%E`, `%G` and `%A`.  No n-char sequence is written |
| `%p` in `printf` | `0x` and eight hexadecimal digits: `0x00001003` |
| `-` within a `%[` scanset | a range, by byte value: `%[a-c-e]` is a, b, c, `-` and e |
| `%p` in `scanf` | a hexadecimal number, with or without `0x`, as `%x` reads it; the pointer is that address |
| `errno` when `fgetpos`, `fsetpos` or `ftell` fails | `ESPIPE`: a pipe or a terminal has no position |
| An n-char sequence in a NaN for `strtod` | the NaN's payload, the low bits of its significand, read as `strtoull` reads with base 0: `nan(123)` has 123 |
| `strtod` on underflow | sets `ERANGE`, for a subnormal result as for zero |
| `malloc(0)`, `calloc` and `realloc` of zero | a null pointer.  clang's library returns a block (chapter 13) |
| Streams at `abort` and `_Exit` | `abort` sends what every stream holds, as `exit` does, and stops; `_Exit` and `quick_exit` send nothing.  Temporary files go either way |
| The status at `abort`, `exit`, `_Exit` and `quick_exit` | `exit(n)`, `_Exit(n)` and `quick_exit(n)` give the host `n` modulo 256; `EXIT_SUCCESS` is 0 and `EXIT_FAILURE` 1.  `abort` gives 134 |
| `system`'s value | -1: there is no command processor |
| `clock_t` and `time_t` | `clock_t` an `unsigned long`, 32 bits of microseconds, wrapping after about 71 minutes; `time_t` a `long long` of seconds (chapter 16) |
| The local time zone and Daylight Saving Time | the host's, from `TZ` or the host's own setting (chapter 16) |
| `clock`'s era | the program's start: the processor time it has used since |
| `TIME_UTC`'s epoch | 1970-01-01 00:00:00 UTC |
| `%Z` in the `"C"` locale | the time zone's abbreviation, `UTC` for `gmtime`'s |
| `<math.h>` and the rounding mode | there is only the one |

The kit's `clock` counted the time of day from its own first call
until this appendix was written, and `freopen` with no name closed
the stream; clang's library said yes to every change of mode and made
none.  A stream opened `"r+"` may be read but not written once it is
changed to `"r"`:

```{.c .run}
#include <stdio.h>

int main(void)
{
    FILE *f = fopen("mode.tmp", "w+");

    fputs("abc", f);
    printf("%d\n", freopen(NULL, "r", f) == f);
    printf("%c %d\n", getc(f), fputc('x', f));
    printf("%d\n", freopen(NULL, "a", f) == NULL);
    fclose(f);
    remove("mode.tmp");
    return 0;
}
```

```{.output}
1
a -1
1
```

## Architecture (J.3.13) {-}

| | |
|---|---|
| The values of `<float.h>`, `<limits.h>` and `<stdint.h>` | chapters 5 and 14 |
| An automatic object reached from another thread | there is one thread |
| Bytes in objects | little-endian: an `unsigned` 0x01020304 is the bytes 4, 3, 2, 1.  Integers in two's complement, `float` and `double` IEEE 754's binary32 and binary64, `long double` the same as `double`, a pointer the 32-bit address (chapter 18) |
| Extended alignments | yes: `_Alignas` takes any power of two for an object of static storage, the linker placing its data so, and up to 2,048 for an automatic one; `aligned_alloc` for an allocated one (chapters 7 and 13) |
| Alignments other than the fundamental types' | any power of two, as above |
| `sizeof` and `_Alignof` | `char` 1, `short` 2, `int`, `long`, `float` and a pointer 4, `long long`, `double` and `long double` 8; their alignments their sizes, but 4 for the 8-byte types, which is `max_align_t`'s (chapter 5) |

```{.c .run}
#include <stdio.h>
#include <string.h>

struct bits { int a : 3; unsigned b : 20; unsigned c : 20; };

int main(void)
{
    struct bits s;
    unsigned char by[sizeof s];
    unsigned v = 0x01020304;

    memset(&s, 0, sizeof s);
    s.a = 7;
    s.b = 1;
    s.c = 1;
    memcpy(by, &s, sizeof s);
    printf("%d %d: %d %d %d %d\n", s.a, (int)sizeof s, by[0], by[1],
           by[4], by[5]);
    memcpy(by, &v, 4);
    printf("%d %d %d %d\n", by[0], by[1], by[2], by[3]);
    printf("%d %d\n", (int)sizeof(long double),
           (int)_Alignof(double));
    return 0;
}
```

```{.output}
-1 8: 15 0 1 0
4 3 2 1
8 4
```

## Locale-specific behaviour (J.4) {-}

| | |
|---|---|
| Members of the character sets past the basic set | all of Unicode, written in UTF-8 |
| Multibyte characters | UTF-8 in `"C.UTF-8"`; in `"C"`, ASCII only, a byte past 0x7F an encoding error (chapter 15) |
| Shift states | none |
| The direction of writing | left to right |
| The decimal-point character | `.` |
| Printing and control characters, and the `is` classes | ASCII's in `"C"`, for wide characters too; Unicode 16.0's for wide characters in `"C.UTF-8"` (chapters 12 and 15) |
| The native environment | `setlocale(LC_ALL, "")`'s, from `LC_ALL`, the category's variable, or `LANG` (chapter 15) |
| More subject sequences for the numeric conversions | none |
| Collation | by byte value in `"C"` |
| `strerror`'s messages | glibc's words: `Success`, `Numerical argument out of domain`, `Unknown error 12345` |
| Time and date formats | `"C"`'s: `%c` is `Thu Jan  1 00:00:00 1970`, `%x` `01/01/70`, `%X` `00:00:00` |
| `towctrans` and `iswctype` | `"toupper"` and `"tolower"`; the twelve classes of 7.30.2.1, by name (chapter 15) |
