# Expressions

An expression computes a value, designates an object or a function,
or does something besides, such as storing a value (C11 6.5).  This
chapter takes the operators in the standard's order, from the
primary expressions to the comma, says what SLOW-32 does where the
standard leaves a choice to the implementation, and ends with the
constant expressions a translator evaluates itself (6.6).

The operators bind as the table says, tightest first.  Each line is
one precedence level; the operators of a level group as the last
column says.

| Operators | Grouping |
|---|---|
| `()` `[]` `.` `->` postfix `++` `--` compound literals | left to right |
| prefix `++` `--` `&` `*` `+` `-` `~` `!` `sizeof` `_Alignof` casts | right to left |
| `*` `/` `%` | left to right |
| `+` `-` | left to right |
| `<<` `>>` | left to right |
| `<` `>` `<=` `>=` | left to right |
| `==` `!=` | left to right |
| `&` | left to right |
| `^` | left to right |
| `\|` | left to right |
| `&&` | left to right |
| `\|\|` | left to right |
| `?:` | right to left |
| `=` `*=` `/=` `%=` `+=` `-=` `<<=` `>>=` `&=` `^=` `\|=` | right to left |
| `,` | left to right |

## Order of evaluation

C fixes which operands an operator takes, not the order in which
they are computed (6.5p3).  The operands of `+`, the arguments of a
call, and the two sides of `=` may be evaluated in any order, and a
program must not depend on one.  Only `&&`, `||`, `?:` and the comma
operator promise an order: the left operand first, completely, with
a sequence point after it.  A call has a sequence point after its
arguments and the function designator are evaluated, before the call
itself.

Changing an object twice between sequence points, or changing it and
reading it for another purpose, is undefined (6.5p2): `i = i++ + 1`,
`a[i] = i++` and `x ^= y ^= x ^= y` have no meaning, and stage08 and
clang give them different answers.  clang warns of the plain cases
(`-Wunsequenced`); stage08 does not.

The logical operators stop as soon as the answer is known, so the
right operand of `&&` runs only when the left is true, and that of
`||` only when the left is false:

```{.c .run}
#include <stdio.h>

static int trace;

static int note(int v)
{
    trace = trace * 10 + v;
    return v;
}

int main(void)
{
    int r = note(1) && (note(2) || note(3)) && note(0) && note(4);
    printf("%d %d\n", r, trace);
    trace = 0;
    r = note(0) ? note(5) : note(6);
    printf("%d %d\n", r, trace);
    return 0;
}
```

```{.output}
0 120
6 6
```

## Primary and postfix expressions

A primary expression is a name, a constant, a string literal, an
expression in parentheses, or a generic selection.  `_Generic`
chooses among expressions by the type of its first operand, after
lvalue conversion: an array becomes a pointer, a function a pointer
to it, and the qualifiers of the top level go (6.5.1.1).  The first
operand is not evaluated.

`a[i]` is `*((a) + (i))`, so `i[a]` is the same element, and a
string literal can be subscripted.  A member of a structure returned
by a function can be read, though it is not an object one can take
the address of.  A compound literal, `(type){ initializers }`, is an
unnamed object: at file scope it lasts for the program, inside a
function until the end of its block, and it is an lvalue.

```{.c .run}
#include <stdio.h>

struct pt { int x, y; };

static struct pt make(int a)
{
    struct pt p = { a, a * 2 };
    return p;
}

int main(void)
{
    int a[3] = { 1, 2, 3 };
    int *cl = (int[]){ 3, 4, 5 };
    struct pt *pp = &(struct pt){ .y = 7 };

    cl[1] = 8;
    pp->x = 9;
    printf("%d %d %d\n", 2[a], "abc"[1], make(3).y);
    printf("%d %d %d\n", cl[0] + cl[1], pp->x, pp->y);
    return 0;
}
```

```{.output}
3 98 6
11 9 7
```

A call converts each argument to its parameter's type when the
function has a prototype.  Without one, and for the arguments that
match the `...` of a variadic function, the default argument
promotions apply instead: the integer promotions, and `float` to
`double` (6.5.2.2).  A function pointer declared with empty
parentheses, `double (*f)()`, has no prototype, so a call through it
takes any arguments and promotes them; the arguments must then agree
with the function's own parameters, or the behaviour is undefined.

Postfix `++` and `--` give the old value and then store the new.
For a `_Bool` the new value is 1 after `++`, and after `--` it is
the opposite of the old.

## Unary operators

`&` takes the address of a function or of an lvalue that is not a
bit-field or a `register` variable; `&(1 + 2)` is refused.  `*`
follows a pointer; `&*p` is `p`, and `*&x` is `x`.  Unary `-` and
`~` promote their operand first, so `-c` for a `char` is an `int`,
and `!` gives an `int`, 0 or 1.

`sizeof` gives the size of a type or of an expression's type, as a
`size_t`, without evaluating the expression, unless it is a
variable-length array (6.5.3.4).  `sizeof` of an array is the whole
array's size; of a parameter declared as an array, a pointer's.
`_Alignof` takes a type name.  `sizeof` may not be given a function
or `void`; as clang does, stage08 warns and makes the answer 1.

```{.c .refuse expect="cannot take the address of an rvalue"}
int g(void)
{
    int *p = &(1 + 2);
    return *p;
}
```

## Casts

A cast converts its operand to the named type, as chapter 5 says of
the conversions, and is not an lvalue.  A scalar converts to any
scalar type, and anything to `void`; a structure does not convert by
a cast.  A cast to the operand's own type still removes the
qualifiers and makes a value of an lvalue.

## Arithmetic

The operands of `*`, `/`, `%`, `+` and `-` go through the usual
arithmetic conversions (chapter 5) before the operation.  Integer
division truncates toward zero, and `%` has the sign of the dividend,
so `(a / b) * b + a % b` is `a` (6.5.5).  Division by zero, and
`INT_MIN / -1`, are undefined.  An `int` result that does not fit is
undefined; an unsigned one wraps, modulo 2^32 or 2^64.

A shift promotes each operand on its own, and the result has the
left operand's promoted type.  Shifting by a negative count, or by
the width of that type or more, is undefined.  A left shift of a
negative value is undefined, as is one whose result does not fit; a
right shift of a negative value is implementation-defined, and on
SLOW-32 it copies the sign bit, so `-8 >> 1` is -4.

```{.c .run}
#include <stdio.h>

int main(void)
{
    int i = -17;
    printf("%d %d %d %d\n", -7 / 2, -7 % 2, 7 / -2, 7 % -2);
    printf("%d %d %u\n", i >> 2, i / 4, (unsigned)i >> 28);
    printf("%d %d %d\n", -1 < 1u, -1 < 1, (unsigned char)200 + 100);
    printf("%u %d\n", -1u / 2, 1u << 31 > 0);
    return 0;
}
```

```{.output}
-3 -1 -3 1
-5 -4 15
0 1 300
2147483647 1
```

`-1 < 1u` is false: the usual conversions take the `int` to
`unsigned int`, where -1 is 4294967295.  A `char` or `unsigned char`
operand is promoted to `int` first, so `(unsigned char)200 + 100` is
300.

Floating arithmetic is IEEE 754 in the operands' type, `float` in
`float` and `double` in `double`: `FLT_EVAL_METHOD` is 0.  Division
by zero gives an infinity, or a NaN for 0/0, and every comparison
with a NaN is false but `!=`.

A pointer and an integer add to a pointer `n` elements along; two
pointers into the same array subtract to the number of elements
between them, a `ptrdiff_t` (`int`).  Only pointers into one array,
or one past its end, may be subtracted or compared with `<`.

## Comparisons

The relational and equality operators give an `int`, 1 or 0.  Their
operands go through the usual conversions, or are pointers: two
pointers to compatible types, or for `==` and `!=` a pointer and a
null pointer constant or a `void *`.

`a < b < c` is `(a < b) < c`, a comparison of 0 or 1 with `c`, which
is seldom what was meant.  stage08 warns of it; clang refuses it by
default.

```{.c .warn expect="chained comparison"}
int between(int a, int b, int c)
{
    return a < b < c;
}
```

## Bitwise and logical operators

`&`, `^` and `|` take integer operands after the usual conversions.
`&&` and `||` take any scalar operands, compare each with 0, and give
an `int`, 0 or 1, evaluating the right operand only when they need
it.

## The conditional operator

`c ? a : b` evaluates `c`, then one of `a` and `b`.  The arms must be
two arithmetic values (the result has their usual converted type),
two structures or unions of one type, two `void` expressions, or two
pointers, one of which may be a null pointer constant (6.5.15).
Pointer arms give a pointer to a type with the qualifiers of both:
`const char *` and `void *` give `const void *`.  A `void` arm beside
another type is clang's extension, which stage08 takes with a
warning; a structure beside anything else is refused.

```{.c .run}
#include <stdio.h>

#define KIND(x) _Generic((x), void *: "void *", \
    const void *: "const void *", const int *: "const int *", \
    double: "double", default: "other")

int main(void)
{
    int n = 1;
    const int c = 2;
    void *vp = &n;
    const char *cp = "s";
    printf("%s\n", KIND(1 ? vp : cp));
    printf("%s\n", KIND(1 ? &n : &c));
    printf("%s\n", KIND(1 ? 1 : 2.0));
    return 0;
}
```

```{.output}
const void *
const int *
double
```

## Assignment

`=` converts the right operand to the left's type and stores it; the
left must be a modifiable lvalue, and the value of the whole is the
value stored, which is not an lvalue (6.5.16).  `a op= b` is
`a = a op b` with `a` evaluated once.  When `b` is floating and `a`
an integer, the operation is done in `b`'s type and the result
converted back.

A store into a bit-field keeps the bits the field has, and the value
of the assignment is the field's new value: `(s.x += 1)` for a 3-bit
unsigned field holding 7 is 0.  A store into a `_Bool`, bit-field or
not, is 1 for any nonzero value, floating values included, so
`b += 0.5` on a `_Bool` holding 0 makes it 1.

```{.c .run}
#include <stdio.h>

struct flags {
    unsigned x : 3;
    int y : 4;
    _Bool on : 1;
};

int main(void)
{
    struct flags f = { 7, 7, 0 };
    _Bool b = 0;
    int a = (f.x += 1);
    int c = (f.y += 1);
    printf("%d %d %u %d\n", a, c, f.x, f.y);
    f.x = 1;
    f.x += 1.75;
    f.on += 2;
    b += 0.5;
    printf("%u %d %d\n", f.x, f.on, b);
    return 0;
}
```

```{.output}
0 -8 0 -8
2 1 1
```

## The comma operator

`a, b` evaluates `a`, discards its value, and then evaluates `b`,
whose type and value are the result's.  In an argument list or an
initializer list the comma separates; put a comma expression there
in parentheses.

## Constant expressions

A constant expression is one the translator evaluates (6.6).  An
integer constant expression has integer operands -- constants,
enumeration constants, character constants, `sizeof` and `_Alignof`,
and floating constants only as the operand of a cast to an integer
type.  Array sizes outside functions, bit-field widths, enumeration
values, case labels and `_Static_assert` need one.

The initializer of an object with static storage may be any
arithmetic constant expression, which takes floating constants
anywhere, or an address constant: the address of a static object or
a function, plus or minus an integer constant.  stage08 evaluates
these as the program would at run time: in the operands' types, a
`double` in `double`.

```{.c .run}
#include <stdio.h>
#include <stddef.h>

struct rec { int id; char name[6]; double weight; };

static int table[10];
static int *slot = &table[3] + 2;
static const char *tail = "hello" + 1;
static size_t where = offsetof(struct rec, weight);
static double third = 1.0 / 3 + (int)2.7;
static int truth = (_Bool)0.5 + !!3.0 + (3.0 && 0.0);
static int mixed = (int)(3.9 * 2) + _Alignof(double);
enum { SIZE = sizeof(struct rec), TWICE = SIZE * 2 };
_Static_assert(SIZE == 20, "rec is 20 bytes");

int main(void)
{
    printf("%td %s %zu\n", slot - table, tail, where);
    printf("%.17g %d %d %d\n", third, truth, mixed, TWICE);
    return 0;
}
```

```{.output}
5 ello 12
2.3333333333333335 2 11 40
```

`(_Bool)0.5` is 1 and `!!3.0` is 1, as they would be at run time.
The sum is not an integer constant expression, because 3.0 and 0.0
are operands of `!` and `&&` rather than of a cast; it is still a
constant for an initializer.
