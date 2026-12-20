# The Library

A hosted C implementation comes with the library of clause 7: the
standard headers and the functions, macros, types and objects they
declare.  This chapter covers the library as a whole:
- which headers there are, and the rules for using them (7.1);
- `errno` (7.5) and `assert` (7.2);
- the common definitions in `<stddef.h>` (7.19);
- the integer types in `<stdint.h>` (7.20), with `<limits.h>`;
- the small headers `<stdbool.h>`, `<stdalign.h>`, `<stdnoreturn.h>`
  and `<iso646.h>`;
- how a program ends.

The chapters after it take the larger headers one at a time.

stage08 cc's library is the kit's own (`selfhost/include` and
`libc.s32a`), and clang's is the runtime's.  The two are different
code with the same behaviour, tested against each other and against
the host's library (chapter 1).

## The headers

All of C11's headers are present except the two whose features are
optional and not provided:

| Header | Clause | Header | Clause |
|---|---|---|---|
| `<assert.h>` | 7.2 | `<stdarg.h>` | 7.16 |
| `<complex.h>` | 7.3 | `<stdbool.h>` | 7.18 |
| `<ctype.h>` | 7.4 | `<stddef.h>` | 7.19 |
| `<errno.h>` | 7.5 | `<stdint.h>` | 7.20 |
| `<fenv.h>` | 7.6 | `<stdio.h>` | 7.21 |
| `<float.h>` | 7.7 | `<stdlib.h>` | 7.22 |
| `<inttypes.h>` | 7.8 | `<stdnoreturn.h>` | 7.23 |
| `<iso646.h>` | 7.9 | `<string.h>` | 7.24 |
| `<limits.h>` | 7.10 | `<tgmath.h>` | 7.25 |
| `<locale.h>` | 7.11 | `<time.h>` | 7.27 |
| `<math.h>` | 7.12 | `<uchar.h>` | 7.28 |
| `<setjmp.h>` | 7.13 | `<wchar.h>` | 7.29 |
| `<signal.h>` | 7.14 | `<wctype.h>` | 7.30 |
| `<stdalign.h>` | 7.15 | | |

`<stdatomic.h>` and `<threads.h>` are absent, and stage08 cc defines
`__STDC_NO_ATOMICS__` and `__STDC_NO_THREADS__` to say so (6.10.8.3).
clang defines `__STDC_NO_THREADS__` only: it brings its own
`<stdatomic.h>`.  Both define `__STDC_UTF_16__` and `__STDC_UTF_32__`,
and neither defines `__STDC_IEC_559__`, `__STDC_IEC_559_COMPLEX__`,
`__STDC_NO_COMPLEX__` or `__STDC_NO_VLA__`: complex arithmetic and
variable length arrays are provided, and the floating point, IEEE
754 in its formats, does not claim all of Annex F.

The kit also has headers past C, `<unistd.h>`, `<fcntl.h>`,
`<dirent.h>` and others, for the operating-system services the
emulator provides (chapter 17).

## Using the headers

A header may be included in any order, any number of times, and each
is complete in itself: it includes or defines what its declarations
need (7.1.2).  It must be included outside any declaration or
definition, and before the first use of anything it declares.

Every name a header is required to declare is there when that header
alone is included.  For instance `NULL` and `size_t` are in each of
the seven headers that C says has them.

A library function may be declared by the program itself instead,
when the declaration needs no type from a header (7.1.4p2):

```{.c .run}
int printf(const char *, ...);
double sqrt(double);
int atoi(const char *);

int main(void)
{
    printf("%g %d\n", sqrt(2.0), atoi("42"));
    return 0;
}
```

```{.output}
1.41421 42
```

## Functions and macros

Any library function may also be defined as a macro (7.1.4p1), as
`getc`, `putc` and the `<ctype.h>` tests are here.  Behind each is a
real function, which a program reaches as follows:
- by its name in parentheses, `(getc)(fp)`, since a function-like
  macro is expanded only when the next token is `(`;
- with `#undef getc`, after which the name is the function's;
- by taking its address, `&getc` or simply `getc` as a value, which
  is always the function's.

A macro standing for a function evaluates each argument exactly once,
as the function would.  The exceptions, which may evaluate the stream
argument more than once, are `getc` and `putc` (7.21.7.5, 7.21.7.8).
Some names are macros only:
- `assert`, `setjmp`, `va_arg` and the other `<stdarg.h>` names;
- the `<math.h>` classification macros (`isnan`, `signbit` and the
  like);
- the generic names of `<tgmath.h>`.

Their address cannot be taken.

```{.c .run}
#include <ctype.h>
#include <stdio.h>
#include <string.h>

#undef toupper

int main(void)
{
    int (*tests[])(int) = { isalpha, isdigit, isspace };
    size_t (*len)(const char *) = strlen;

    printf("%d %d %d ", tests[0]('a') != 0, tests[1]('a') != 0,
           (isspace)(' ') != 0);
    printf("%c %u\n", toupper('q'), (unsigned)len("four"));
    return 0;
}
```

```{.output}
1 0 1 Q 4
```

## Reserved identifiers

Some identifiers belong to the implementation, and a program that
declares one, or defines one as a macro, has undefined behaviour
(7.1.3):
- in every scope, any name beginning with an underscore and an
  uppercase letter, or with two underscores;
- at file scope, any name beginning with an underscore;
- with external linkage, every name the library declares, whether
  or not its header is included;
- at file scope, or as a macro, any name a header declares, in a
  file that includes that header;
- the names 7.31 sets aside for later versions of C.  These include
  `str`, `mem` and `wcs` followed by a lowercase letter, `is` and
  `to` followed by one, `E` followed by a digit or an uppercase
  letter, and names beginning with `int` or `uint` and ending in
  `_t`.

Every other name is the program's.  stage08 cc declares nothing
before a program begins, except under reserved names such as
`__builtin_va_list`, so a program that includes no header may use
`bool`, `size_t` or `va_list` as names of its own.  Using one of them
as a type without the header that declares it is an error.

The headers also declare some names that C leaves to the program,
from POSIX and the systems it grew out of.  They include `getline`,
`fileno`, `fdopen` and `ssize_t` in `<stdio.h>`, `setenv`, `putenv`
and `mkstemp` in `<stdlib.h>`, `SIGPIPE` and `SIGALRM` in
`<signal.h>`, `M_PI` in `<math.h>`, and `PATH_MAX` in `<limits.h>`.
A program that includes one of those headers should not declare
those names for its own purposes; stage08 cc and clang both refuse
one that does.

One identifier at file scope is a function, an object or a typedef,
never two of them (6.7p3-p4):

```{.c .refuse expect="redefinition of 'count' as different kind of symbol"}
int count(void);
int count = 0;
```

## errno

`<errno.h>` defines `errno`, a modifiable `int` lvalue, and the
positive, distinct error numbers `EDOM`, `ERANGE` and `EILSEQ` (7.5).
`errno` is 0 when the program starts.  The library sets it when a
function's description says it does.  The library never sets it to 0,
so the way to learn whether a call failed is to set `errno` to 0
before it, and look after.  `strerror` gives a message for each
number.

The math functions set `errno`: `math_errhandling` includes
`MATH_ERRNO`.  `EDOM` means an argument outside the function's domain,
as in `sqrt(-1)`.  `ERANGE` means a result too large to represent, or
an exact infinity from a finite argument, as in `log(0)`.  The kit
defines more numbers for the operating-system services, `ENOENT` and
the like (chapter 17).

```{.c .run}
#include <errno.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

int main(void)
{
    long n;
    double d;

    printf("%d\n", errno);              /* 0 at the start */
    errno = 0;
    n = strtol("99999999999", NULL, 10);
    printf("%ld %d\n", n, errno == ERANGE);
    errno = 0;
    d = sqrt(-1.0);
    printf("%d %d\n", isnan(d) != 0, errno == EDOM);
    errno = 0;
    n = strtol("42", NULL, 10);         /* success leaves it alone */
    printf("%ld %d\n", n, errno);
    return 0;
}
```

```{.output}
0
2147483647 1
1 1
42 0
```

## assert

`assert(e)` does nothing when `e` is true.  When it is false, it
writes a message to the standard error stream and calls `abort`
(7.2.1.1).  The message gives the expression as written, the function,
the file and the line:

    Assertion failed: v > 0, function check, file prog.c, line 14.

The program then ends with status 134, as an `abort` does.

When the macro `NDEBUG` is defined at the point where `<assert.h>` is
included, `assert(e)` expands to `((void)0)` and `e` is not evaluated.
`<assert.h>` may be included again, and each inclusion defines
`assert` afresh by the `NDEBUG` of that moment (7.2p1).
`static_assert` is `_Static_assert` (chapter 7).

```{.c .run}
#include <stdio.h>

#define NDEBUG
#include <assert.h>
static int quiet(int v) { assert(v > 100); return v; }

#undef NDEBUG
#include <assert.h>
static int loud(int v) { assert(v > 0); return v; }

static_assert(sizeof(int) == 4, "int is 32 bits");

int main(void)
{
    printf("%d %d\n", quiet(1), loud(2));
    return 0;
}
```

```{.output}
1 2
```

## <stddef.h>

| Name | Here |
|---|---|
| `size_t` | `unsigned int`: the type of `sizeof` |
| `ptrdiff_t` | `int`: the difference of two pointers |
| `wchar_t` | `unsigned int`: a wide character (chapter 15) |
| `max_align_t` | a structure of 16 bytes, aligned to 4 |
| `NULL` | `((void *)0)` |
| `offsetof(type, member)` | the member's offset in bytes, a `size_t` constant |

`max_align_t`'s alignment is the greatest any object needs without
`_Alignas`, here 4 (chapter 5).  `offsetof` takes a member designator,
which may name a member of a member or an array element:
`offsetof(struct s, a[2].b)` (7.19p3).

## <stdint.h> and <limits.h>

The exact-width types exist in all four widths.  The least-width and
fast types are the same as the exact-width ones.

| Types | Are |
|---|---|
| `int8_t`, `uint8_t` | `signed char`, `unsigned char` |
| `int16_t`, `uint16_t` | `short`, `unsigned short` |
| `int32_t`, `uint32_t` | `int`, `unsigned int` |
| `int64_t`, `uint64_t` | `long long`, `unsigned long long` |
| `intptr_t`, `uintptr_t` | `int`, `unsigned int` |
| `intmax_t`, `uintmax_t` | `long long`, `unsigned long long` |

Each type has its limits, `INT8_MIN`, `UINT32_MAX`, `INTPTR_MAX` and
so on.  There are also limits for types other headers declare:
- `SIZE_MAX`;
- `PTRDIFF_MIN` and `PTRDIFF_MAX`;
- `SIG_ATOMIC_MIN` and `SIG_ATOMIC_MAX`;
- `WCHAR_MIN` and `WCHAR_MAX`;
- `WINT_MIN` and `WINT_MAX`.

`INT8_C(v)` through `UINTMAX_C(v)` write a constant of the
corresponding least type, promoted: `INT64_C(1)` is a `long long`, and
`UINT8_C(1)` an `int` (7.20.4).  `<inttypes.h>` includes
`<stdint.h>`, and adds the `printf` and `scanf` conversions for these
types (chapter 13).

`<limits.h>` gives the ranges of the basic integer types:

| Macro | Value | Macro | Value |
|---|---|---|---|
| `CHAR_BIT` | 8 | `MB_LEN_MAX` | 4 |
| `SCHAR_MIN` | -128 | `SCHAR_MAX` | 127 |
| `UCHAR_MAX` | 255 | `CHAR_MIN`, `CHAR_MAX` | -128, 127 |
| `SHRT_MIN` | -32768 | `SHRT_MAX` | 32767 |
| `USHRT_MAX` | 65535 | `UINT_MAX` | 4294967295 |
| `INT_MIN` | -2147483648 | `INT_MAX` | 2147483647 |
| `LONG_MIN`, `LONG_MAX` | as `INT_` | `ULONG_MAX` | as `UINT_MAX` |
| `LLONG_MIN` | -9223372036854775808 | `LLONG_MAX` | 9223372036854775807 |
| `ULLONG_MAX` | 18446744073709551615 | | |

Each macro has the type its value would have as an expression of the
type it describes: `UINT_MAX` is an `unsigned int`, `LONG_MAX` a
`long` (5.2.4.2.1).

```{.c .run}
#include <inttypes.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>

int main(void)
{
    int64_t big = INT64_C(1) << 40;
    uint8_t small = UINT8_MAX;

    printf("%" PRId64 " %u %d\n", big, small, INT_MIN < 0);
    printf("%zu %u\n", SIZE_MAX, (unsigned)sizeof(intptr_t));
    return 0;
}
```

```{.output}
1099511627776 255 1
4294967295 4
```

## The small headers

`<stdbool.h>` defines `bool` as `_Bool`, `true` as 1, `false` as 0, and
`__bool_true_false_are_defined` as 1 (7.18).  `<stdalign.h>` defines
`alignas` and `alignof` as `_Alignas` and `_Alignof`, and
`__alignas_is_defined` and `__alignof_is_defined` as 1 (7.15).
`<stdnoreturn.h>` defines `noreturn` as `_Noreturn` (7.23).
`<iso646.h>` defines eleven alternative spellings of operators
(7.9):

| Macro | Is | Macro | Is |
|---|---|---|---|
| `and` | `&&` | `and_eq` | `&=` |
| `bitand` | `&` | `bitor` | `\|` |
| `compl` | `~` | `not` | `!` |
| `not_eq` | `!=` | `or` | `\|\|` |
| `or_eq` | `\|=` | `xor` | `^` |
| `xor_eq` | `^=` | | |

## The end of a program

A program ends in one of these ways (7.22.4):

| Way | Runs | Flushes streams | Status |
|---|---|---|---|
| return from `main` | `atexit` functions | yes | the value |
| `exit(n)` | `atexit` functions | yes | `n` |
| `quick_exit(n)` | `at_quick_exit` functions | no | `n` |
| `_Exit(n)` | nothing | no | `n` |
| `abort()` | nothing | yes, here | 134 |

`atexit` and `at_quick_exit` each take at least 32 functions, as C
requires; the kit's library takes 32 of each, and clang's more for
`atexit`.  They run in the reverse of the order they were registered.  A function
registered while they run is run too.  `EXIT_SUCCESS` is 0 and
`EXIT_FAILURE` is 1.  The status is that of the emulator running the
program, so a shell sees it; it is taken modulo 256, as POSIX does.
Whether `abort` flushes is left to the implementation (7.22.4.1p2);
here it does, in both libraries.

```{.c .run}
#include <stdio.h>
#include <stdlib.h>

static void first(void) { printf("registered first, run last\n"); }
static void second(void) { printf("registered second, run first\n"); }

int main(void)
{
    atexit(first);
    atexit(second);
    printf("main returns\n");
    return EXIT_SUCCESS;
}
```

```{.output}
main returns
registered second, run first
registered first, run last
```
