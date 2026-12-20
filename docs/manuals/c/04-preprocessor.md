# The preprocessor

Before a C program is compiled, its text passes through the
preprocessor, which reads the lines that begin with `#` --
the *directives* -- and acts on them: it brings in other files,
replaces macros, and leaves out the parts of the text a condition
rules out (C11 6.10).  What comes out is the text the compiler
proper sees.

stage08 cc has no option to show that text; there is no `-E`.  When
an expansion is in doubt, `#` (below) will turn it into a string the
program can print.

## Directives

A directive is a line whose first character, after any spaces, tabs
and comments, is `#` (or its digraph `%:`).  The name of the
directive follows, with spaces allowed between, and the directive
ends at the end of the line -- or of the last line a backslash joins
to it (chapter 3).  A `#` anywhere else on a line is not a
directive, in a group of lines being compiled or in one being
skipped.

| Directive | Does |
|---|---|
| `#include` | reads another file in its place |
| `#define`, `#undef` | define a macro, and forget it |
| `#if`, `#ifdef`, `#ifndef`, `#elif`, `#else`, `#endif` | conditional inclusion |
| `#line` | sets the line number and file name |
| `#error` | stops the compilation with a message |
| `#pragma` | a request to the compiler |
| `#` alone | nothing (the null directive) |

Any other name after `#` is an error, `invalid preprocessing
directive`, in a group being compiled.  That includes GCC's and
clang's `#warning`, `#include_next` and `#ident`, which are not C11.
In a group being skipped, only the names of the conditional
directives matter, to keep count of the nesting; anything else
there is passed over.

## Including files

```c
#include <name>
#include "name"
#include macro-text
```

The line is replaced by the named file's text, read as if it had
been there.  The difference between the two spellings is where the
file is looked for: chapter 2 has the search.  In the third form
the rest of the line is macro-replaced first and must then be one of
the other two (6.10.2p4):

```{.file name="vers2.h"}
static const char *version = "two";
```

```{.c .run}
#include <stdio.h>
#define xstr(s) str(s)
#define str(s) #s
#define INCFILE(n) vers ## n
#include xstr(INCFILE(2).h)

int main(void)
{
    puts(version);
    return 0;
}
```

```{.output}
two
```

A header usually guards itself against being read twice: its
contents sit inside `#ifndef NAME` ... `#endif`, with `#define NAME`
the first thing inside.  `#pragma once` in a header has the same
effect -- the file is not read again in that compilation.

`__has_include(<name>)` and `__has_include("name")` in `#if` are 1
when `#include` would find the file and 0 when it would not.  They
are not C11 (C23 adds them), but stage08 and clang both have them,
and `#ifdef __has_include` asks whether the compiler does.

## Object-like macros

```c
#define NAME replacement-text
```

From here on, each `NAME` in the text is replaced by the text that
follows it on the line, spaces at its ends removed.  The text may be
empty.  `NAME` must be an identifier; inside a string literal or a
character constant, or as part of a longer identifier, it is not the
macro.

A macro may be defined again only with the same text -- the same
tokens, with white space between them in the same places.  stage08
refuses a different definition; clang warns and takes the new one.
`#undef NAME` forgets the definition, after which it may be defined
anew; `#undef` of a name that is not a macro does nothing.

```{.c .refuse expect="'LIMIT' macro redefined differently"}
#define LIMIT 100
#define LIMIT 200
int limit = LIMIT;
```

The replacement is text, and it goes where the name was before the
expression around it is read.  That is why a macro meant as a value
wants parentheses round it, and round each use of a parameter:

```{.c .run}
#include <stdio.h>
#define SUM 1 + 2
#define GOOD_SUM (1 + 2)
#define SQUARE(x) x * x
#define GOOD_SQUARE(x) ((x) * (x))

int main(void)
{
    printf("%d %d\n", SUM * 2, GOOD_SUM * 2);
    printf("%d %d\n", SQUARE(1 + 1), GOOD_SQUARE(1 + 1));
    return 0;
}
```

```{.output}
5 6
3 4
```

## Function-like macros

```c
#define NAME(parameters) replacement-text
```

The `(` must follow the name with no space between; with a space,
the macro is object-like and the parenthesis is part of its text.
The parameters are identifiers separated by commas, and there may be
none.

A function-like macro is replaced only where its name is followed by
`(`, perhaps on a later line; the name alone is left as it is, so a
function and a macro may share a name.  The arguments run to the
matching `)`, separated by the commas not inside parentheses of their
own -- a comma inside braces or brackets does separate arguments.
Each argument may be empty, and there must be as many as there are
parameters (`F()` gives a one-parameter macro an empty argument):

```{.c .refuse expect="too few arguments to function-like macro"}
#define ADD(a, b) ((a) + (b))
int x = ADD(1);
```

Each argument is macro-replaced on its own, completely, before it is
put in place of its parameter -- except where the parameter is the
operand of `#` or `##`.

### The # operator

`#` before a parameter makes a string literal of the argument, as it
was written: spaces at its ends are dropped, each run of white space
inside it becomes one space, and a `"` or `\` inside a string literal
or character constant in it gets a `\` before it.  The argument is not
macro-replaced; to stringize what a macro becomes, go through a
second macro, as `xstr` does:

```{.c .run}
#include <stdio.h>
#define str(s) #s
#define xstr(s) str(s)
#define LIMIT 100

int main(void)
{
    puts(str(LIMIT));
    puts(xstr(LIMIT));
    puts(str(  "a\n"   'q'  ));
    puts(xstr(__LINE__));
    return 0;
}
```

```{.output}
LIMIT
100
"a\n" 'q'
11
```

### The ## operator

`##` between two tokens of a replacement joins them into one, in
either kind of macro.  An argument beside `##` goes in as written,
not macro-replaced first, and the joined token is then rescanned.
The result must be one token; stage08 does not check that, and a
paste that makes two (`+` and `/`) leaves them as two, where clang
calls it an error.

```{.c .run}
#include <stdio.h>
#define CAT(a, b) a ## b
#define XCAT(a, b) CAT(a, b)
#define VERSION 3

int CAT(table, 1) = 10;
int XCAT(table, VERSION) = 30;

int main(void)
{
    printf("%d %d %d\n", table1, table3, CAT(0x, 1f));
    return 0;
}
```

```{.output}
10 30 31
```

### Variable arguments

A macro whose last parameter is `...` takes any number of arguments
past its named ones, and `__VA_ARGS__` in its text stands for them,
commas included:

```{.c .run}
#include <stdio.h>
#define SHOW(fmt, ...) printf("[" fmt "]\n", __VA_ARGS__)
#define COUNT(...) \
    (sizeof (int[]){0, __VA_ARGS__} / sizeof (int) - 1)

int main(void)
{
    SHOW("%d %s", 7, "seven");
    printf("%zu %zu\n", COUNT(), COUNT(4, 5, 6));
    return 0;
}
```

```{.output}
[7 seven]
0 3
```

C11 has no way to drop the comma before an empty `__VA_ARGS__`.
GCC's `, ## __VA_ARGS__` does it in clang, and C23's `__VA_OPT__`;
stage08 has neither.  `__VA_ARGS__` is a name for this use only.

## Rescanning

After a macro is replaced, the text that results is scanned again,
with the rest of the line after it, for more macros to replace
(6.10.3.4).  A macro is not replaced inside its own replacement,
though: the name met again there is left as it is, and stays so
through any later scan.  So a macro may be defined in terms of an
object of its own name:

```{.c .run}
#include <stdio.h>

int count = 5;
int g = 1;
#define count (count + 1)
#define f(a) a * g
#define g(a) f(a)

int main(void)
{
    printf("%d\n", count);
    printf("%d\n", f(2)(9));
    return 0;
}
```

```{.output}
6
18
```

The second is the standard's own example.  `f(2)` becomes `2 * g`,
and the rescan takes the `(9)` after it: `g(9)` becomes `f(9)`.
Whether that `f`, met inside the replacement of `f` but with its
argument from outside it, is replaced is left open (6.10.3.4p4).
clang and stage08 both replace it, making `2 * 9 * g` -- the `g`
alone is not a call of the macro, so it is the variable.

The replacement is text here, so stage08 puts a space between a
replacement and what follows it wherever the two would otherwise run
together into another token -- a `+` before `=`, a number before
`.5`.  That changes nothing in a program, but `#` shows it:

```{.c .run .unlike}
#include <stdio.h>
#define str(s) #s
#define xstr(s) str(s)
#define PLUS +

int main(void)
{
    puts(xstr(PLUS=));
    return 0;
}
```

```{.output}
+ =
```

clang prints `+=`.

## Conditional inclusion

```c
#if constant-expression
...
#elif constant-expression
...
#else
...
#endif
```

Of the groups of lines between these directives, the first whose
condition is not zero is compiled and the others are skipped; the
`#else` group is compiled when none is.  `#elif` and `#else` are
optional, and the groups nest.  `#ifdef NAME` is `#if defined NAME`,
and `#ifndef NAME` is `#if !defined NAME`.

The expression is an integer constant expression, and is worked out
this way (6.10.1):

1. `defined NAME` and `defined(NAME)` become 1 if `NAME` is a
   macro and 0 if it is not.
2. The macros in the line are replaced.
3. Every identifier left is 0.  That includes keywords: `#if
   sizeof(int)` is an error, `true` is 0.
4. The arithmetic is done in `intmax_t` and `uintmax_t`, 64 bits:
   a constant too big for `long long`, or one with a `u`, is
   unsigned, and so are the operations it takes part in.  Character
   constants have the values they have in the program.

There are no casts, no floating constants and no assignments.  A
division by zero is an error where it is worked out; on the side of
`&&`, `||` or `?:` that is not, it is not.

```{.c .run}
#include <stdio.h>
#define SUM 1 + 2
#define LEVEL 2

#if SUM * 2 == 5 && 'A' == 65 && !defined NOT_A_MACRO
#define FIRST "macros, then arithmetic"
#endif

#if -1 > 0u
#define SECOND "-1 > 0u: unsigned"
#endif

#if LEVEL > 1 || 1 / 0
#define THIRD "no division"
#endif

#if defined __has_include && __has_include(<stdio.h>)
#define FOURTH "stdio.h is there"
#endif

int main(void)
{
    puts(FIRST);
    puts(SECOND);
    puts(THIRD);
    puts(FOURTH);
    return 0;
}
```

```{.output}
macros, then arithmetic
-1 > 0u: unsigned
no division
stdio.h is there
```

In a group being skipped, the text need only be made of the
characters of C: a comment, or an apostrophe in prose, ends with its
line.  The directives there are read only for their nesting, so
`#if 0` ... `#endif` is the way to leave out text that itself has
comments in it.

## #line, #error and #pragma

`#line N` makes the next line number `N`, and `#line N "file"`
changes the file name too.  Both go into messages and into
`__LINE__` and `__FILE__`.  A program that writes C uses them to
point messages at its own source.  `N` must be from 1 to
2147483647.

`#error text` stops the compilation; the message is the file, the
line, and the text:

```{.c .refuse expect=".c:3: error: #error: this program needs a 64-bit int"}
#include <limits.h>
#if INT_MAX < 9223372036854775807
#error this program needs a 64-bit int
#endif
```

`#pragma once` is described above, and `#pragma pack` below.  The
standard pragmas of 6.10.6 are taken as clang takes them, their words
not macro-expanded.  `#pragma STDC FP_CONTRACT` and `CX_LIMITED_RANGE`,
followed by `ON`, `OFF` or `DEFAULT`, ask for what stage08 always does
(it never fuses a multiply and an add, and divides complex numbers in
full); either is refused but at file scope or at the start of a
compound statement, and in a structure.  `FENV_ACCESS` and
`FENV_ROUND` are passed over with a warning that they are not
supported, as by clang for SLOW-32, and a malformed or unknown `STDC`
pragma is warned of.  Every other pragma is accepted and ignored.
`_Pragma("text")` is the operator form: it is `#pragma text`, and
since it is an expression of the text and not a line, a macro can
make one.

```{.c .run}
#include <stdio.h>
#define PRAGMA(x) _Pragma(#x)
PRAGMA(STDC FP_CONTRACT OFF)

int main(void)
{
#line 100 "generated.c"
    printf("%s %d\n", __FILE__, __LINE__);
    return 0;
}
```

```{.output}
generated.c 100
```

`#pragma pack` is clang's, which is GCC's and Microsoft's: it sets
the most any member of a structure or union defined after it may be
aligned to, so that a structure matches a layout fixed elsewhere --
a file's header, a device's registers.

| Form | Effect |
|---|---|
| `pack(n)` | members aligned to at most `n`, a power of two up to 16 |
| `pack()` | members aligned as their types are again |
| `pack(push)`, `pack(push, n)` | the value saved, then `n` set |
| `pack(push, name)`, `pack(push, name, n)` | the same, the save labelled |
| `pack(pop)`, `pack(pop, n)` | the last value saved restored, then `n` |
| `pack(pop, name)` | back to the save labelled `name`, those after it dropped |
| `pack(show)` | a warning that says the value |

The arguments are macro-expanded.  The value is the one in force at
a definition's `{`.  It caps an `_Alignas` too, and it changes how
bit-fields are placed: under any `pack` a bit-field takes the next
bit, whatever boundary that crosses (chapter 7).  A malformed pragma
is passed over with a warning, as are a `pop` with nothing saved, a
header that leaves the value changed, and a `push` never popped by
the end of the file.

```{.c .run}
#include <stdio.h>
#include <stddef.h>

#pragma pack(push, 1)
struct header {             /* 7 bytes, as on the disk */
    char tag[3];
    unsigned length;
};
struct bits {
    unsigned char flag : 7;
    unsigned count : 32;    /* bits 7 to 38 */
};
#pragma pack(pop)

int main(void)
{
    struct bits b = { 1, 4000000000u };

    printf("%zu %zu %zu\n", sizeof(struct header),
           offsetof(struct header, length), sizeof(struct bits));
    printf("%u %u\n", (unsigned)b.flag, b.count);
    return 0;
}
```

```{.output}
7 3 5
1 4000000000
```

## Predefined macros

| Macro | Value |
|---|---|
| `__FILE__` | the source file's name as a string, as it was given (`"prog.c"`, or the path the header was found by) |
| `__LINE__` | the line number |
| `__DATE__` | the date of the compilation, `"Mmm dd yyyy"`, the day padded with a space |
| `__TIME__` | the time, `"hh:mm:ss"` |
| `__STDC__` | 1 |
| `__STDC_HOSTED__` | 1: the whole library is there |
| `__STDC_VERSION__` | `201112L`, C11 |
| `__STDC_UTF_16__`, `__STDC_UTF_32__` | 1: `char16_t` and `char32_t` values are UTF-16 and UTF-32 |
| `__STDC_NO_ATOMICS__` | 1: there is no `<stdatomic.h>` |
| `__STDC_NO_THREADS__` | 1: there is no `<threads.h>` |
| `__slow32__`, `__SLOW32__` | 1 |
| `__SIZEOF_POINTER__` | 4 |
| `__S12CC__` | 1: the compiler is stage08 cc |

`__STDC_IEC_559__` is not defined: SLOW-32's floating point is IEEE
754, but the library falls short of all of Annex F.  Complex types
and variable length arrays are there, so `__STDC_NO_COMPLEX__` and
`__STDC_NO_VLA__` are not defined.  clang defines neither
`__STDC_NO_ATOMICS__` (it has atomics) nor `__S12CC__`, and adds
names of its own, `__clang__` and many `__SIZEOF_` and `__INT_`
macros, which stage08 lacks.

None of these may be defined or undefined by the program; nor may
`defined`.  stage08 refuses the attempt where clang warns.  The
macros `-D` defines on the command line (chapter 2) are defined
before the first line, as if by `#define`.

`__func__`, the name of the function it is in, looks like these but
is not a macro: it is chapter 9's.
