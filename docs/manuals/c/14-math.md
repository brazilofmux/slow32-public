# Mathematics

This chapter covers five headers:
- `<float.h>` (5.2.4.2.2) describes the floating types.
- `<math.h>` (7.12) is the mathematical library.
- `<fenv.h>` (7.6) is the floating-point environment.
- `<complex.h>` (7.3) is complex arithmetic.
- `<tgmath.h>` (7.25) chooses among them by the types of the arguments.

## The floating types

`float` is IEEE 754's binary32 and `double` its binary64.  `long
double` is a type of its own, as C requires, but it has the same
representation and range as `double`.

The machine adds, subtracts, multiplies, divides and takes square roots
in both formats, and converts between them and the integers.  Each
result is correctly rounded: the representable value nearest the exact
one, ties going to the even value.  Subnormal numbers, infinities and
NaNs are all supported.

There is no fused multiply-add instruction.  Neither compiler fuses
`a * b + c` into one operation (6.5p8 would allow it): each `*` and
each `+` rounds.  So a program gives the same answer whichever compiler
built it.

`FLT_EVAL_METHOD` is 0: a `float` expression is evaluated in `float`, a
`double` one in `double`, with no wider intermediate results.
`float_t` and `double_t` are `float` and `double`.  Constant
expressions are evaluated in the same way, so a static initializer
gets the value the same expression would have at run time.

```{.c .run}
#include <stdio.h>

static float folded = 16777216.0f + 1.0f - 16777216.0f;

int main(void)
{
    volatile float big = 16777216.0f, one = 1.0f, tenth = 0.1f;

    printf("%g %g\n", big + one - big, folded);   /* 2^24 + 1 */
    printf("%.17g\n", (double)(tenth * 3.0f));
    printf("%.17g\n", 0.1 * 3.0);
    printf("%d %d %d\n", (int)sizeof(float), (int)sizeof(double),
           (int)sizeof(long double));
    return 0;
}
```

```{.output}
0 0
0.30000001192092896
0.30000000000000004
4 8 8
```

`2^24 + 1` is not a `float`, so `big + one` rounds back to `big`; in a
wider type it would not.

`<float.h>` describes the two formats; `long double`'s macros are
`double`'s.

| Macro | `float` | `double` |
|---|---|---|
| `_MANT_DIG` | 24 | 53 |
| `_DIG` | 6 | 15 |
| `_DECIMAL_DIG` | 9 | 17 |
| `_MIN_EXP`, `_MAX_EXP` | -125, 128 | -1021, 1024 |
| `_MIN_10_EXP`, `_MAX_10_EXP` | -37, 38 | -307, 308 |
| `_MIN` | 1.17549435e-38 | 2.2250738585072014e-308 |
| `_TRUE_MIN` | 0x1p-149 | 0x1p-1074 |
| `_MAX` | 3.40282347e+38 | 1.7976931348623157e+308 |
| `_EPSILON` | 1.19209290e-07 | 2.2204460492503131e-16 |
| `_HAS_SUBNORM` | 1 | 1 |

Each name is the column's prefix, `FLT` or `DBL` (or `LDBL`), joined to
the row's.  `FLT_RADIX` is 2, `DECIMAL_DIG` 17 and `FLT_ROUNDS` 1, to
nearest, the only rounding there is.  A `float` printed with `%.9g` or
a `double` with `%.17g` reads back as the same value.

Neither compiler defines `__STDC_IEC_559__`, the promise of Annex F,
because the machine has no exception flags and no other rounding
modes (see `<fenv.h>`, below).  The arithmetic itself is IEEE 754's.

## <math.h>

Every function of 7.12 is there in three forms, `double` and, with the
suffixes `f` and `l`, `float` and `long double`: `sin`, `sinf`,
`sinl`.  Both libraries build the same functions from the same source,
musl's libm, so a program prints the same digits whichever compiler
built it.  The exceptions are the square roots, which are the
machine's, and `nan`, which is written as C defines it (below).

How accurate the results are:
- `sqrt` and `fma` are correctly rounded.
- `fmod`, `remainder`, `remquo`, the rounding functions, `ldexp`,
  `scalbn`, `frexp`, `modf`, `copysign`, `fabs`, `fmax`, `fmin` and
  `nextafter` are exact.
- The trigonometric, hyperbolic, exponential and logarithmic functions,
  `pow`, `cbrt`, `hypot` and `erf` are accurate to within about an ulp
  (a unit in the last place).
- `lgamma` and `tgamma` can be several ulps off, most near the points
  where `lgamma` is zero.

`slow32-dbt` may compute the slower functions with the host's own
library, which can differ from musl's in the last bit.  The other
emulators run musl's.

```{.c .run}
#include <math.h>
#include <stdio.h>

int main(void)
{
    double x = 0.5;

    printf("%.15f %.15f %.15f\n", sin(x), cos(x), tan(x));
    printf("%.15f %.15f %.15f\n", exp(x), log(x), pow(x, 1.5));
    printf("%.15f %.15f\n", atan2(1, -1), hypot(3, 4));
    printf("%.10f %.10f\n", tgamma(x), lgamma(x));
    printf("%.7f %.7f\n", sinf(0.5f), sqrtf(2.0f));
    return 0;
}
```

```{.output}
0.479425538604203 0.877582561890373 0.546302489843790
1.648721270700128 -0.693147180559945 0.353553390593274
2.356194490192345 5.000000000000000
1.7724538509 0.5723649429
0.4794255 1.4142135
```

### Errors

`math_errhandling` is `MATH_ERRNO`: a function reports an error by
setting `errno`, never by raising an exception flag, which the machine
does not have (7.12.1).  The kinds of error and their values:
- A domain error, an argument outside the function's domain, such as
  `sqrt(-1)` or `acos(2)`, gives a NaN and sets `errno` to `EDOM`.
- A pole error, an exact infinite result from finite arguments, such as
  `log(0)` or `pow(0, -1)`, gives an infinity and sets `errno` to
  `ERANGE`.
- An overflow, a finite result too large for the type, such as
  `exp(1000)`, gives `HUGE_VAL` with the right sign and sets `errno` to
  `ERANGE`.
- An underflow, a result too small for a normal number, gives the
  rounded result, perhaps zero, and leaves `errno` alone: C lets the
  library choose (7.12.1p6).

A NaN argument gives a NaN without an error, and so does an infinite
one where the result is infinite: `exp(INFINITY)` is infinity.

The functions that return an integer, `ilogb`, `lrint`, `lround` and
their `ll` forms, set nothing.  When the value does not fit, `lrint`
and `lround` give `LONG_MAX` or `LONG_MIN`, whose value C leaves
unspecified.  `ilogb(0)` is `FP_ILOGB0` and `ilogb(NAN)` is
`FP_ILOGBNAN`; both are `INT_MIN`.

```{.c .run}
#include <errno.h>
#include <math.h>
#include <stdio.h>

static void show(const char *what, double r)
{
    printf("%-11s %-5g %s\n", what, r, errno == EDOM ? "EDOM"
           : errno == ERANGE ? "ERANGE" : "-");
    errno = 0;
}

int main(void)
{
    volatile double zero = 0, one = 1;

    show("sqrt(-1)", fabs(sqrt(-one)));
    show("log(0)", log(zero));
    show("pow(0,-1)", pow(zero, -one));
    show("exp(1000)", exp(1000 * one));
    show("exp(-1000)", exp(-1000 * one));
    show("fmod(1,0)", fabs(fmod(one, zero)));
    show("lgamma(-1)", lgamma(-one));
    show("atan2(0,0)", atan2(zero, zero));
    return 0;
}
```

```{.output}
sqrt(-1)    nan   EDOM
log(0)      -inf  ERANGE
pow(0,-1)   inf   ERANGE
exp(1000)   inf   ERANGE
exp(-1000)  0     -
fmod(1,0)   nan   EDOM
lgamma(-1)  inf   ERANGE
atan2(0,0)  0     -
```

(`fabs` takes the sign off the NaNs, whose sign C does not fix.)

### Classification and comparison

The classification macros take an argument of any real floating type,
evaluated once:
- `fpclassify(x)` is `FP_NAN`, `FP_INFINITE`, `FP_ZERO`,
  `FP_SUBNORMAL` or `FP_NORMAL`.
- `isfinite`, `isinf`, `isnan` and `isnormal` test for those classes.
- `signbit(x)` tests the sign, and is true for -0 and for a NaN whose
  sign bit is set.

An ordinary comparison with a NaN is false, `!=` aside.  The macros
`isgreater`, `isgreaterequal`, `isless`, `islessequal` and
`islessgreater` compare in the same way, and `isunordered(x, y)` is
true when either is a NaN.  C lets the operators raise the invalid
exception on a NaN and these not; with no exceptions here, the only
difference is in style.

```{.c .run}
#include <float.h>
#include <math.h>
#include <stdio.h>

static const char *cls(double x)
{
    switch (fpclassify(x)) {
    case FP_NAN:       return "nan";
    case FP_INFINITE:  return "infinite";
    case FP_ZERO:      return "zero";
    case FP_SUBNORMAL: return "subnormal";
    default:           return "normal";
    }
}

int main(void)
{
    double v[] = { 1.0, -0.0, DBL_MIN / 2, INFINITY, NAN };
    int i;

    for (i = 0; i < 5; i++)
        printf("%-9s finite %d signbit %d\n", cls(v[i]), isfinite(v[i]),
               signbit(v[i]) != 0);
    printf("%d %d %d\n", NAN == NAN, isunordered(1.0, NAN),
           islessgreater(1.0, 2.0f));
    printf("%d %d\n", -0.0 == 0.0, signbit(-0.0) != signbit(0.0));
    return 0;
}
```

```{.output}
normal    finite 1 signbit 0
zero      finite 1 signbit 1
subnormal finite 1 signbit 0
infinite  finite 0 signbit 0
nan       finite 0 signbit 0
0 1 1
1 1
```

### Rounding to an integer

Six functions round to an integral value, and C gives each its own
rule:
- `floor` rounds down and `ceil` up.
- `trunc` rounds toward zero, as a conversion to an integer type does.
- `round` rounds to nearest with halfway cases away from zero.
- `rint` and `nearbyint` round in the current rounding mode, which is
  always to nearest with halfway cases to even.

`lround`, `llround`, `lrint` and `llrint` round as `round` and `rint`
do and return a `long` or `long long`.

```{.c .run}
#include <math.h>
#include <stdio.h>

int main(void)
{
    double v[] = { 2.5, 3.5, -2.5, -2.7 };
    int i;

    for (i = 0; i < 4; i++)
        printf("%4g: floor %2g ceil %2g trunc %2g round %2g rint %2g\n",
               v[i], floor(v[i]), ceil(v[i]), trunc(v[i]), round(v[i]),
               rint(v[i]));
    printf("%ld %ld\n", lround(-2.5), lrint(-2.5));
    return 0;
}
```

```{.output}
 2.5: floor  2 ceil  3 trunc  2 round  3 rint  2
 3.5: floor  3 ceil  4 trunc  3 round  4 rint  4
-2.5: floor -3 ceil -2 trunc -2 round -3 rint -2
-2.7: floor -3 ceil -2 trunc -2 round -3 rint -3
-3 -2
```

### The other names

`HUGE_VAL`, `HUGE_VALF` and `HUGE_VALL` are positive infinities.
`INFINITY` is a `float` infinity, and `NAN` a quiet `float` NaN.

`nan("n")` is `strtod("NAN(n)", NULL)`, as C defines it (7.12.11.2),
and `nanf` and `nanl` are `strtof`'s and `strtold`'s.  So the payload
is the one `strtod` gives, the number `n` in the NaN's low bits
(chapter 13).

`<math.h>` also defines POSIX's constants `M_PI`, `M_E`, `M_SQRT2` and
the rest, as `double` constants.  A strictly conforming program
may not use them; they are there because ported programs do.

## <fenv.h>

The floating-point environment is the rounding mode and the exception
flags.  The machine has one rounding mode, to nearest with ties to
even, and no flags, so `<fenv.h>` defines what C allows a machine with
neither to define:
- `FE_TONEAREST` is 0.
- `FE_ALL_EXCEPT` is 0.
- `FE_DFL_ENV` is the default environment.

There is no `FE_UPWARD`, `FE_DOWNWARD`, `FE_TOWARDZERO`, `FE_INEXACT`
or the rest, and a program can test for each with `#ifdef`.

The functions all exist:
- `fegetround()` returns `FE_TONEAREST`.
- `fesetround` succeeds, returning 0, only for `FE_TONEAREST`.
- The exception functions succeed when asked about no exceptions,
  which is all `FE_ALL_EXCEPT` names, and `fetestexcept` returns 0.
- `fegetenv`, `fesetenv`, `feholdexcept` and `feupdateenv` succeed.

`#pragma STDC FENV_ACCESS` changes nothing, and stage08 warns that it
is ignored, as clang does; so does `FENV_ROUND`.  `#pragma STDC
FP_CONTRACT` and `CX_LIMITED_RANGE` ask for what is always done
(chapter 4).

```{.c .run}
#include <fenv.h>
#include <stdio.h>

int main(void)
{
    printf("%d %d\n", fegetround() == FE_TONEAREST,
           fesetround(FE_TONEAREST));
#ifdef FE_UPWARD
    printf("rounding upward: %d\n", fesetround(FE_UPWARD));
#else
    printf("no FE_UPWARD\n");
#endif
    printf("%d %d\n", feclearexcept(FE_ALL_EXCEPT),
           fetestexcept(FE_ALL_EXCEPT));
    return 0;
}
```

```{.output}
1 0
no FE_UPWARD
0 0
```

## <complex.h>

Both compilers have C's complex types, `float _Complex`, `double
_Complex` and `long double _Complex`, which `<complex.h>` lets a
program write `float complex` and so on.  Each is a pair of the real
type, real part first.  `I` is `_Complex_I`, the imaginary unit, a
`float _Complex`.  The imaginary types of Annex G are not there, and
`_Imaginary_I` is not defined.

`CMPLX(x, y)`, `CMPLXF` and `CMPLXL` make a complex number from its
parts.  The parts are kept as they are, where `x + y * I` computes
`y * I` as a complex product: with `y` infinite, that is `NAN +
INFINITY * I`, and the sum has a NaN real part.

`creal`, `cimag`, `cabs`, `carg`, `conj` and `cproj` take a number
apart.  The functions of 7.3.5 to 7.3.8 are there in all three
precisions: `cexp`, `clog`, `cpow`, `csqrt`, the trigonometric and
hyperbolic functions and their inverses.  They are musl's, as the real
functions are.

Annex G is optional, and `__STDC_IEC_559_COMPLEX__` is not defined.
But the arithmetic keeps G.5.1's properties.  A product or quotient
with an infinite operand is infinite, not NaN, a finite number over an
infinite one is zero, and a nonzero number over zero is infinite.
Division scales its operands so that no intermediate result overflows
or underflows when the quotient is representable.

```{.c .run}
#include <complex.h>
#include <math.h>
#include <stdio.h>

static void show(const char *what, double complex z)
{
    printf("%-10s %g%+gi\n", what, creal(z), cimag(z));
}

int main(void)
{
    double complex z = 1.0 + 2.0 * I, w = CMPLX(3, -4);

    show("z * w", z * w);
    show("z / w", z / w);
    show("conj(z)", conj(z));
    show("csqrt(-4)", csqrt(-4));
    show("cexp(i pi)", cexp(I * acos(-1)));
    printf("%g %g\n", cabs(w), carg(I));
    show("inf * w", CMPLX(INFINITY, 0) * w);
    show("w / inf", w / CMPLX(INFINITY, INFINITY));
    show("w / 0", w / 0.0);
    show("1e300 / ", CMPLX(1e300, 1e300) / CMPLX(1e300, 1e-300));
    return 0;
}
```

```{.output}
z * w      11+2i
z / w      -0.2+0.4i
conj(z)    1-2i
csqrt(-4)  0+2i
cexp(i pi) -1+1.22465e-16i
5 1.5708
inf * w    inf-infi
w / inf    -0-0i
w / 0      inf-infi
1e300 /    1+1i
```

## <tgmath.h>

`<tgmath.h>` includes `<math.h>` and `<complex.h>` and replaces each
function that has more than one version with a macro that chooses by
the types of its arguments:
- A `float` argument chooses the `f` function, and `long double` the
  `l` one.
- `double` or an integer type chooses the plain one.
- With more than one argument, the widest type wins: `pow(2.0f, 3)` is
  `pow`, because 3 counts as a `double`.
- A complex argument chooses the complex function where there is one:
  `sqrt` of a `double complex` is `csqrt`, and `fabs` of one is `cabs`.

Each argument is evaluated once.  The macros are written with
`_Generic`, which both compilers have.

```{.c .run}
#include <stdio.h>
#include <tgmath.h>

#define TYPE(e) _Generic((e), float: "float", double: "double", \
    long double: "long double", float complex: "float complex", \
    double complex: "double complex", default: "other")

int main(void)
{
    float f = 2;
    long double l = 2;
    double complex z = CMPLX(-4, 0);

    printf("%s %s %s\n", TYPE(sqrt(f)), TYPE(sqrt(2)), TYPE(sqrt(l)));
    printf("%s %s\n", TYPE(pow(f, f)), TYPE(pow(f, 3)));
    printf("%s %s\n", TYPE(sqrt(z)), TYPE(fabs(z)));
    printf("%.9g %.17g\n", (double)sqrt(f), sqrt(2));
    printf("%g%+gi\n", creal(sqrt(z)), cimag(sqrt(z)));
    return 0;
}
```

```{.output}
float double long double
float double
double complex double
1.41421354 1.4142135623730951
0+2i
```
