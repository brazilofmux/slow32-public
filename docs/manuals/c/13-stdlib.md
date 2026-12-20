# General Utilities

`<stdlib.h>` (7.22) collects the library's general utilities: numeric
conversions, pseudo-random numbers, memory management, the
environment, sorting and searching, and integer arithmetic.
`<inttypes.h>` (7.8) adds the format macros and functions for the
integer types of `<stdint.h>`.  The ways a program ends, `exit`,
`atexit`, `abort` and the rest, are in chapter 10.  The multibyte
functions, `mblen`, `mbtowc`, `wctomb`, `mbstowcs` and `wcstombs`, are
in chapter 15 with the rest of the wide-character library.

## Converting strings to numbers

`strtol`, `strtoll`, `strtoul` and `strtoull` read an integer from the
start of a string (7.22.1.4):
- They skip white space.
- They take an optional sign.
- They read the digits of the base given.

Bases run from 2 to 36, with the letters `a` to `z` (either case)
standing for 10 to 35.  A base of 16 allows a `0x` before the digits.
Base 0 takes the number as a C constant would be read: `0x` for
hexadecimal, a leading `0` for octal, otherwise decimal.

Each stores, through its second argument when that is not null, a
pointer to the first character it did not use.  When it found no
number it stores the string itself and returns 0, which is how a
program tells "0" from nothing.  A value out of the type's range
gives the nearest end of the range, `LONG_MAX` or `LONG_MIN` or
`ULONG_MAX`, and sets `errno` to `ERANGE`.  For the unsigned functions,
a minus sign negates the value in the unsigned type, as in C
arithmetic: `strtoul("-1", ...)` is `ULONG_MAX`.

`long` is 32 bits here, so `strtol` and `strtoul` have 32-bit ranges;
`strtoll` and `strtoull` read 64-bit values.

```{.c .run}
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>

static void show(const char *s, int base)
{
    char *end;
    long v;

    errno = 0;
    v = strtol(s, &end, base);
    printf("%-12s base %2d: %ld, used %d, ERANGE %d\n", s, base, v,
           (int)(end - s), errno == ERANGE);
}

int main(void)
{
    show("  -42xyz", 10);
    show("0x1F", 0);
    show("0x1F", 16);
    show("017", 0);
    show("zz", 36);
    show("12", 2);
    show("abc", 10);
    show("3000000000", 10);
    printf("%lu %llu\n", strtoul("-1", NULL, 10),
           strtoull("18446744073709551615", NULL, 10));
    return 0;
}
```

```{.output}
  -42xyz     base 10: -42, used 5, ERANGE 0
0x1F         base  0: 31, used 4, ERANGE 0
0x1F         base 16: 31, used 4, ERANGE 0
017          base  0: 15, used 3, ERANGE 0
zz           base 36: 1295, used 2, ERANGE 0
12           base  2: 1, used 1, ERANGE 0
abc          base 10: 0, used 0, ERANGE 0
3000000000   base 10: 2147483647, used 10, ERANGE 1
4294967295 18446744073709551615
```

`strtod`, `strtof` and `strtold` read a floating number (7.22.1.3):
- a decimal number, with an optional exponent after `e`;
- a hexadecimal one, `0x` and hexadecimal digits with an optional
  binary exponent after `p`, as in C source;
- `inf` or `infinity`;
- `nan`, or `nan(` digits, letters and underscores `)`.

Letters may be in either case.  The result is correctly rounded, to
nearest with ties to even, however many digits the string has.
`strtold` is `strtod`, as `long double` is `double` here.

A result too large for the type is `HUGE_VAL` (or `HUGE_VALF`), an
infinity, with the input's sign, and `errno` is set to `ERANGE`.  A
result too small for a normal number underflows.  C lets the library
choose when `errno` is set then (7.22.1.3p10).  Here it is set when the
result is zero from a nonzero input, or a subnormal number that is not
the input exactly: IEEE 754's underflow, as glibc has it.

`nan(n)` gives a quiet NaN.  The `n`, which C leaves to the library,
is read as glibc reads it: an integer in C's notation, placed in the
low bits of the NaN.  The parentheses are part of the number only when
everything in them is a digit, a letter or `_` and the `)` is there;
otherwise the number ends after `nan`.

```{.c .run}
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>

static void show(const char *s)
{
    char *end;
    double d;

    errno = 0;
    d = strtod(s, &end);
    printf("%-12s %-24.17g used %2d, ERANGE %d\n", s, d,
           (int)(end - s), errno == ERANGE);
}

int main(void)
{
    show("3.14abc");
    show("  -1e-3");
    show("0x1.8p3");
    show("1e400");
    show("1e-400");
    show("4e-320");
    show("-Infinity");
    show("nan(12)");
    show("nan(1 2)");
    show("1e");
    show(".");
    printf("%.9g %.17g\n", strtof("0.1", NULL),
           strtod("0.1", NULL));
    return 0;
}
```

```{.output}
3.14abc      3.1400000000000001       used  4, ERANGE 0
  -1e-3      -0.001                   used  7, ERANGE 0
0x1.8p3      12                       used  7, ERANGE 0
1e400        inf                      used  5, ERANGE 1
1e-400       0                        used  6, ERANGE 1
4e-320       3.999955468730732e-320   used  6, ERANGE 1
-Infinity    -inf                     used  9, ERANGE 0
nan(12)      nan                      used  7, ERANGE 0
nan(1 2)     nan                      used  3, ERANGE 0
1e           1                        used  1, ERANGE 0
.            0                        used  0, ERANGE 0
0.100000001 0.10000000000000001
```

`strtod` takes the longest prefix that is a number: in `1e` that is
`1`, unlike `scanf`, which reads the `e` and cannot give it back
(chapter 11).

`atoi`, `atol`, `atoll` and `atof` are the same conversions in base 10
without the end pointer and without error reporting: `atoi(s)` is
`(int)strtol(s, NULL, 10)` when the value fits, and when it does not
the behaviour is undefined.  A program that must know whether its
input was a number uses the `strto` functions.

## Pseudo-random numbers

`rand()` returns the next number of a pseudo-random sequence, from 0 to
`RAND_MAX`, which is 65535 here.  `srand(seed)` starts the sequence
again from a seed; a program that never calls it gets the sequence of
seed 1.  The generator is the standard's own sample (7.22.2.2p5), and
both libraries give the same sequence, so a program prints the same
numbers whichever compiler built it.  It is fine for games and tests,
and not for cryptography.

```{.c .run}
#include <stdio.h>
#include <stdlib.h>

int main(void)
{
    int i;

    for (i = 0; i < 4; i++)
        printf("%d ", rand());
    printf("\n");
    srand(1);
    printf("%d\n", rand());             /* seed 1 again */
    srand(42);
    for (i = 0; i < 4; i++)
        printf("%d ", rand() % 6 + 1);  /* dice */
    printf("\n");
    return 0;
}
```

```{.output}
16838 38526 10113 50283 
16838
4 2 2 6 
```

## Memory

`malloc(size)` allocates an object of `size` bytes whose value is
indeterminate, and `calloc(n, size)` an array of `n` objects of `size`
bytes, all bits zero.  `realloc(p, size)` changes the size of an
object, moving it if it must.  The contents are kept up to the smaller
of the old and new sizes, and the new pointer is returned.
`aligned_alloc(alignment, size)` allocates with an alignment that is a
power of two.  `free(p)` releases an object; `free(NULL)` does nothing.

A block from `malloc`, `calloc` and `realloc` is aligned to 8 bytes,
more than any type needs: `_Alignof(max_align_t)` is 4.  A type made
stronger with `_Alignas` needs `aligned_alloc`.

When there is not enough memory, each returns a null pointer and
leaves `errno` alone, and `realloc` leaves the old object as it was.
`calloc` checks that `n * size` does not overflow.  A request of more
than 1 GB is refused outright.  The address space is 256 MB unless the
program was linked with a larger one, and the heap shares it with the
program and its stack.

A size of 0 is the library's choice in C (7.22.3p1).  Here `malloc(0)`
and `calloc(0, n)` return a null pointer, and `realloc(p, 0)` frees `p`
and returns a null pointer.  So a program that may ask for 0 bytes
must not take a null result as a failure.

```{.c .run}
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

int main(void)
{
    int *v = calloc(4, sizeof *v), *w;
    char *s;
    int i;

    for (i = 0; i < 4; i++)
        v[i] += i * 10;
    w = realloc(v, 8 * sizeof *w);
    if (w == NULL)
        return 1;
    for (i = 4; i < 8; i++)
        w[i] = i * 10;
    for (i = 0; i < 8; i++)
        printf("%d ", w[i]);
    printf("\n");
    free(w);

    s = malloc(strlen("copy") + 1);
    strcpy(s, "copy");
    printf("%s\n", s);
    free(s);

    s = aligned_alloc(64, 128);
    printf("%d\n", (int)((unsigned long)s % 64));
    free(s);
    return 0;
}
```

```{.output}
0 10 20 30 40 50 60 70 
copy
0
```

Using an object after it is freed, freeing it twice, freeing a pointer
that did not come from these functions, and writing past the end of an
object are undefined.  The reference emulator's memcheck mode
(`slow32 -m`) reports the first of these, and reads of freed and
uninitialised memory (chapter 18).

## The environment

`getenv(name)` returns the value of an environment variable, or a null
pointer if there is none.  The environment is the host's: the
emulator passes it to the program.  The string returned must not be
changed.

`system(command)` asks a command processor to run a command.  There is
none here: `system(NULL)` returns 0 to say so, and any other call
returns -1.

```{.c .run env="GREETING=hello"}
#include <stdio.h>
#include <stdlib.h>

int main(void)
{
    const char *g = getenv("GREETING");

    printf("%s\n", g ? g : "(none)");
    printf("%d\n", getenv("SURELY_NOT_SET_ANYWHERE") == NULL);
    printf("%d\n", system(NULL));
    return 0;
}
```

```{.output}
hello
1
0
```

## Sorting and searching

`qsort(base, n, size, compare)` sorts an array of `n` elements of
`size` bytes.  `compare(a, b)` is called with pointers to two elements
and returns a negative value, zero or a positive value as the first is
less than, equal to or greater than the second.  The sort is not
stable: equal elements may end in any order.  It takes time in
proportion to n log n for every input, sorted, reversed and all-equal
included.

`bsearch(key, base, n, size, compare)` looks for `key` in an array
sorted by `compare`, which is called with the key first.  It returns a
pointer to a matching element, or a null pointer; when several match,
it may return any of them.

```{.c .run}
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

struct city { const char *name; int pop; };

static int by_name(const void *a, const void *b)
{
    return strcmp(((const struct city *)a)->name,
                  ((const struct city *)b)->name);
}

static int by_pop(const void *a, const void *b)
{
    int x = ((const struct city *)a)->pop;
    int y = ((const struct city *)b)->pop;

    return (x > y) - (x < y);           /* not x - y: it can overflow */
}

int main(void)
{
    struct city c[] = { {"Tulsa", 413}, {"Austin", 979},
                        {"Boise", 237}, {"Omaha", 486} };
    struct city key = { "Boise", 0 }, *f;
    int i;

    qsort(c, 4, sizeof c[0], by_pop);
    for (i = 0; i < 4; i++)
        printf("%s ", c[i].name);
    printf("\n");
    qsort(c, 4, sizeof c[0], by_name);
    f = bsearch(&key, c, 4, sizeof c[0], by_name);
    printf("%s %d\n", f->name, f->pop);
    key.name = "Waco";
    printf("%d\n", bsearch(&key, c, 4, sizeof c[0], by_name) == NULL);
    return 0;
}
```

```{.output}
Boise Tulsa Omaha Austin 
Boise 237
1
```

## Integer arithmetic

`abs`, `labs` and `llabs` return the absolute value of an `int`, a
`long` and a `long long`.  The absolute value of the most negative
value is not representable, and taking it is undefined.

`div`, `ldiv` and `lldiv` return the quotient and remainder of a
division together, in a structure of type `div_t`, `ldiv_t` or
`lldiv_t` with members `quot` and `rem`.  The quotient is truncated
toward zero, as `/` truncates, and `quot * denom + rem` is the
numerator.

```{.c .run}
#include <stdio.h>
#include <stdlib.h>

int main(void)
{
    div_t d = div(-7, 2);
    lldiv_t q = lldiv(7000000000LL, -3);

    printf("%d %ld %lld\n", abs(-5), labs(-70000L), llabs(-5LL));
    printf("%d %d\n", d.quot, d.rem);
    printf("%lld %lld\n", q.quot, q.rem);
    return 0;
}
```

```{.output}
5 70000 5
-3 -1
-2333333333 1
```

## <inttypes.h>

`<inttypes.h>` includes `<stdint.h>` and gives, for each of its integer
types, the `printf` and `scanf` conversion that fits it.  The `printf`
macros are `PRI`, then a conversion (`d`, `i`, `o`, `u`, `x` or `X`),
then the type: `8`, `16`, `32` or `64` for the exact-width types,
`LEAST` or `FAST` and a width for the others, `MAX` for `intmax_t` and
`PTR` for `intptr_t`.  The `scanf` macros are the same with `SCN`, and
have no `X`.  Each is a string literal, joined to the rest of the
format by the compiler: `"%" PRId64`.

It also has `imaxabs` and `imaxdiv` (with `imaxdiv_t`), and
`strtoimax`, `strtoumax`, `wcstoimax` and `wcstoumax`, the `strtol`
family for `intmax_t` and `uintmax_t`, which are 64 bits here.

```{.c .run}
#include <inttypes.h>
#include <stdio.h>

int main(void)
{
    int64_t big = -9000000000;
    uint16_t small = 65535;
    uint8_t byte;
    uintptr_t p = 0x1000;
    imaxdiv_t d = imaxdiv(INTMAX_MAX, 1000000000);

    printf("%" PRId64 " %" PRIu16 " %#" PRIxPTR "\n", big, small, p);
    printf("%" PRIX32 " %" PRIoLEAST8 "\n", UINT32_C(0xbeef),
           (uint_least8_t)8);
    sscanf("200", "%" SCNu8, &byte);
    printf("%d\n", byte);
    printf("%" PRIdMAX " %" PRIdMAX "\n", d.quot, d.rem);
    printf("%" PRIuMAX "\n", strtoumax("0xFFFFFFFFFFFFFFFF", NULL, 0));
    return 0;
}
```

```{.output}
-9000000000 65535 0x1000
BEEF 10
200
9223372036 854775807
18446744073709551615
```
