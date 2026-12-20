# Types

Every object and every expression in C has a type, which says how
many bytes the value takes, what the bits mean, and what may be done
with it.  The standard fixes the kinds of type and leaves most of the
sizes to the implementation (C11 6.2.5); this chapter gives SLOW-32's
choices, which are clang's for the same machine, so that the two
compilers' objects agree.  It ends with the conversions between
types (6.3).

## The types and their sizes

| Type | Size | Alignment | Values |
|---|---|---|---|
| `_Bool` | 1 | 1 | 0 and 1 |
| `char` | 1 | 1 | -128 to 127: plain `char` is signed |
| `signed char`, `unsigned char` | 1 | 1 | -128 to 127, 0 to 255 |
| `short`, `unsigned short` | 2 | 2 | -32768 to 32767, 0 to 65535 |
| `int`, `unsigned int` | 4 | 4 | -2147483648 to 2147483647, 0 to 4294967295 |
| `long`, `unsigned long` | 4 | 4 | as `int` |
| `long long`, `unsigned long long` | 8 | 4 | -2^63 to 2^63-1, 0 to 2^64-1 |
| `float` | 4 | 4 | IEEE 754 single precision |
| `double`, `long double` | 8 | 4 | IEEE 754 double precision |
| `float _Complex` | 8 | 4 | two `float`s, real part first |
| `double _Complex`, `long double _Complex` | 16 | 4 | two `double`s |
| pointers | 4 | 4 | addresses 0 to 2^32-1 |

`long` is the size of `int` and `long long` twice that: the
"ILP32" arrangement of most 32-bit machines.  `long double` is
`double`.  No type is aligned past 4 bytes, the alignment of the
stack, so a `double` or a `long long` in a structure needs only a
multiple of 4: `struct { char c; double d; }` is 12 bytes.  The
library's types are these:

| Type | Is |
|---|---|
| `size_t`, `uintptr_t` | `unsigned int` |
| `ptrdiff_t`, `intptr_t` | `int` |
| `intmax_t`, `uintmax_t` | `long long`, `unsigned long long` |
| `wchar_t` | `unsigned int`, 32 bits |
| `char16_t`, `char32_t` | `unsigned short`, `unsigned int` |
| `wint_t`, `sig_atomic_t` | `int` |
| `max_align_t` | a structure of 16 bytes, alignment 4 |
| `int_fastN_t` | the exact-width type of N bits: `int_fast16_t` is `short` |

`<limits.h>`, `<stdint.h>` and `<float.h>` give the limits as the
standard names them.

```{.c .run}
#include <stdio.h>
#include <limits.h>
#include <float.h>
#include <stdint.h>

int main(void)
{
    printf("%zu %zu %zu %zu\n", sizeof(long), sizeof(long long),
           sizeof(long double), sizeof(void *));
    printf("%d %d %ld %lld\n", CHAR_MIN, CHAR_MAX, LONG_MAX,
           LLONG_MAX);
    printf("%d %d %g %g\n", DBL_MANT_DIG, DBL_DIG, DBL_EPSILON,
           DBL_MAX);
    printf("%d %d\n", FLT_EVAL_METHOD, FLT_ROUNDS);
    printf("%zu %ju\n", SIZE_MAX, UINTMAX_MAX);
    return 0;
}
```

```{.output}
4 8 8 4
-128 127 2147483647 9223372036854775807
53 15 2.22045e-16 1.79769e+308
0 1
4294967295 18446744073709551615
```

## Representations

Integers are two's complement, and bytes are in little-endian
order: the low byte of an `int` is at its lowest address.  A signed
integer's negative values are those of two's complement, and none of
its bit patterns is a trap.

`float` and `double` are IEEE 754 binary32 and binary64, with their
infinities, NaNs and subnormal numbers.  Arithmetic is done in the
type of the operands (`FLT_EVAL_METHOD` is 0): a `float` sum is
rounded to `float`.  The rounding is to nearest (`FLT_ROUNDS` is 1),
and a multiply and an add are never fused into one operation.
`__STDC_IEC_559__` is not defined, because the library falls short of
all of Annex F (chapter 14).

Pointers of every type are addresses of 4 bytes, alike in
representation; the null pointer is address 0.  A pointer converted
to `uintptr_t` and back is the same pointer.

```{.c .run}
#include <stdio.h>
#include <string.h>
#include <stdint.h>

int main(void)
{
    int one = 1;
    double d = -2.5;
    unsigned char b[4];
    uint64_t bits;

    memcpy(b, &one, 4);
    memcpy(&bits, &d, 8);
    printf("%d %d %d %d\n", b[0], b[1], b[2], b[3]);
    printf("%016llx\n", (unsigned long long)bits);
    printf("%d %d\n", (char)200, (signed char)-1 < 0);
    return 0;
}
```

```{.output}
1 0 0 0
c004000000000000
-56 1
```

## Enumerations

The constants of an enumeration have type `int`, and each value must
fit in one.  The enumerated type itself is `unsigned int` when none
of its constants is negative, and `int` when one is -- clang's choice
and GCC's (6.7.2.2p4 leaves it to the implementation).  It matters
in arithmetic: with `enum color { RED, GREEN } c = RED;`, `c > -1` is
false, as for any `unsigned` value, while `RED > -1` is true.

```{.c .run}
#include <stdio.h>

enum color { RED, GREEN, BLUE };
enum step { BACK = -1, STAY, AHEAD };

int main(void)
{
    enum color c = RED;
    enum step s = STAY;

    printf("%d %d %d\n", c > -1, s > -1, RED > -1);
    printf("%u\n", c - 1);
    printf("%zu\n", sizeof c);
    return 0;
}
```

```{.output}
0 1 1
4294967295
4
```

An enumeration named but never defined, as in `enum later *p;`, is
an incomplete type: a pointer to it may be declared, but not an
object of it.

## Bit-fields

A bit-field is a member of a structure with a width in bits.  Its
type is `int`, `unsigned int`, `_Bool`, or a `char` or `short` type;
a plain `int` bit-field is signed.  `long long` and the other wider
types, which clang allows as an extension, are refused:

```{.c .refuse expect="bit-field must have char/short/int base type"}
struct record {
    unsigned long long serial : 40;
};
```

Bit-fields are laid out from the low bits of a unit upward, as
clang lays them out, and one does not cross a boundary of its type's
alignment.  A bit-field narrower than `int` is promoted to `int`
(below); one of 32 bits of `unsigned int` stays `unsigned int`.

## Conversions

### The integer promotions

In arithmetic, a value of a type narrower than `int` -- `_Bool`, the
`char` types, the `short` types, `char16_t`, and a bit-field narrower
than 32 bits -- is first converted to `int`, which holds all their
values (6.3.1.1).  So two `unsigned short`s multiply as `int`s: 65535
times 65535 does not fit, which is undefined behaviour, and the
result is in practice negative.

### The usual arithmetic conversions

The two operands of most binary operators are converted to a common
type (6.3.1.8): if either is floating, the wider floating type;
otherwise, after the promotions, the operand of lower rank is
converted to the other's type -- and when the signed type cannot hold
all the unsigned type's values, both become the unsigned type.
Because `long` is no wider than `unsigned int`, an `unsigned int`
and a `long` become `unsigned long`, and `-1L < 0u` is false;
`long long` is wider, so `-1LL < 0u` is true.

```{.c .run}
#include <stdio.h>
#define TYPE(x) _Generic((x), int: "int", unsigned: "unsigned", \
    long: "long", unsigned long: "unsigned long", \
    long long: "long long", float: "float", double: "double", \
    default: "other")

int main(void)
{
    unsigned short us = 1;
    unsigned u = 1;
    long l = 1;
    float f = 1;

    puts(TYPE(us + us));
    puts(TYPE(u + l));
    puts(TYPE(u + 1LL));
    puts(TYPE(f * l));
    puts(TYPE(f + 1.0));
    printf("%d %d %d\n", -1 < 0u, -1L < 0u, -1LL < 0u);
    return 0;
}
```

```{.output}
int
unsigned long
long long
float
double
0 0 1
```

### Integer conversions

A value converted to an unsigned type is reduced modulo 2^N, N the
type's width: `(unsigned)-1` is 4294967295, `(unsigned char)300` is
44.  Converted to a signed type that cannot hold it, the result is
the implementation's choice (6.3.1.3p3); here it is the value modulo
2^N read as two's complement, so `(signed char)200` is -56 and
`(int)3000000000u` is -1294967296.  To `_Bool`, every value but zero
is 1.

### Floating conversions

A floating value converted to an integer type loses its fraction,
rounding toward zero: `(int)2.9` is 2 and `(int)-2.9` is -2.  If the
integer part does not fit, the behaviour is undefined.  An integer
converted to floating, and a `double` to `float`, round to the
nearest value the type holds, to the even one on a tie; past the
type's range the result is an infinity.

```{.c .run}
#include <stdio.h>

int main(void)
{
    printf("%d %d %d\n", (int)2.9, (int)-2.9, (_Bool)0.1);
    printf("%.9g %.17g\n", (float)16777217,
           (double)9007199254740993LL);
    printf("%.9g %g\n", (float)0.1, (float)1e40);
    printf("%u %d\n", (unsigned char)300, (signed char)200);
    return 0;
}
```

```{.output}
2 -2 1
16777216 9007199254740992
0.100000001 inf
44 -56
```

### Pointers

A pointer converts to and from `void *` without a cast, and the null
pointer constant to any pointer type.  Other conversions between
pointer types need a cast, as do those between pointers and integers.
A pointer to a function may be assigned only a pointer to a
compatible function type -- the same return type, and the same
parameters when both have prototypes:

```{.c .refuse expect="conversion between incompatible pointer types"}
static int count(void) { return 0; }
int (*handler)(int) = count;
```
