# Expressions

This chapter is ISO 6.7, expressions, and 6.6.6, the required
functions.  Section 6.8 has Turbo Pascal's arithmetic.

## Operators and precedence {#precedence}

| Level | Operators |
|---|---|
| 1 | `not` |
| 2 | `*` `/` `div` `mod` `and` |
| 3 | `+` `-` `or` |
| 4 | `=` `<>` `<` `>` `<=` `>=` `in` |

The first level binds most closely.  Operators of one level are taken
from left to right, and there can be only one of the fourth in an
expression without parentheses.

`and` binds more closely than a comparison.  So two comparisons joined
by it need parentheses, `(a > 2) and (a < 5)`; without them the program
is refused, since `2 and a` is no Boolean expression:

```{.pascal .refuse expect="boolean expression expected"}
program between(output);
var
   a: integer;
begin
   a := 3;
   if a > 2 and a < 5 then writeln('yes')
end.
```

A sign stands at the beginning of a simple expression and applies to
its whole first term: `-a mod 3` is `-(a mod 3)`.  It cannot follow an
operator, so `2 * -3` is refused and `2 * (-3)` is what to write.

The operands are evaluated from left to right (section 1.3).

## Integer arithmetic {#integers}

`+`, `-`, `*`, `div` and `mod` of integers give integers.

`i div j` drops the fraction, toward zero.  *j* must not be 0.

`i mod j` is never negative: it is what must be taken from *i* to leave
a multiple of *j*.  *j* must be greater than 0.  This is not the
remainder of `div` when *i* is negative, and not what Turbo Pascal and
most other languages give.

```{.pascal .run}
program divide(output);
var
   i: integer;
begin
   i := -7;
   writeln(i div 2, i mod 3);
   writeln(-7 div 2, -7 mod 3)
end.
```

```{.output}
         -3          2
         -3         -1
```

The second line's `mod` is of 7, negated after.

A result that does not fit in 32 bits is an error, and caught.  p7
takes -2147483648, one below `-maxint`, as an integer like any other.

## Real arithmetic {#reals}

`/` always gives a real, also of two integers.  `+`, `-` and `*` give a
real if either operand is one; the other is converted.

Each operation gives the double nearest to the exact result (section
1.2, E.9).  Since 0.1 has no exact value in binary, `0.1 + 0.2 = 0.3` is
false, as it is everywhere with such arithmetic.  Compare reals by how
close they are.

A result too large is an error, and so is division by zero; both are
caught.  A result too small becomes zero or loses digits, and is no
error.

## Boolean expressions

`and`, `or` and `not` take Booleans only.  The right operand of `and`
and `or` is not evaluated when the left one decides (section 1.3), so
the first of two conditions can guard the second:

```{.pascal .run}
program guard(output);
type
   node = record value: integer end;
var
   p: ^node;
begin
   p := nil;
   if (p <> nil) and (p^.value = 1) then writeln('one')
   else writeln('no node')
end.
```

```{.output}
no node
```

The comparisons are Boolean operators too, with `false < true`.  For
Booleans *a* and *b*, `a <= b` says that *a* implies *b*, and `a <> b`
that just one of them holds.

## Comparisons {#comparisons}

| Operands | Operators |
|---|---|
| numbers, of either type | all six |
| `char`, Booleans, values of an enumeration | all six |
| strings of one length | all six |
| sets | `=` `<>` `<=` `>=` |
| pointers | `=` `<>` |
| an ordinal value and a set | `in` |

Strings are compared character by character, by the characters' codes:
the digits come before the capitals, and those before the small
letters.  `s <= t` for sets says that every member of *s* is one of
*t*.

Arrays other than strings, records and files cannot be compared.

## Sets

`+` is the union, `*` the intersection and `-` the difference of two
sets.  A set is written as its members between brackets, values and
ranges, which need not be constants:

```{.pascal .run}
program sieve(output);
var
   s: set of 1..30;
   i: integer;
begin
   i := 10;
   s := [1..i, i + 2, 20] - [3..5];
   for i := 1 to 30 do
      if i in s then write(i:3);
   writeln;
   writeln([2, 7] <= s, [] = s * [3..5])
end.
```

```{.output}
  1  2  6  7  8  9 10 12 20
 True True
```

## The required functions {#functions}

| Function | Argument | Result |
|---|---|---|
| `abs(x)` | a number | its absolute value, of the same type |
| `sqr(x)` | a number | its square, of the same type |
| `sin(x)`, `cos(x)` | a number, in radians | real |
| `arctan(x)` | a number | real, from -pi/2 to pi/2 |
| `exp(x)` | a number | real, *e* to the power *x* |
| `ln(x)` | a number above 0 | real |
| `sqrt(x)` | a number not below 0 | real |
| `trunc(x)` | a real | the integer part, toward zero |
| `round(x)` | a real | the nearest integer |
| `ord(x)` | an ordinal value | its ordinal number |
| `chr(i)` | an integer, 0 to 255 | the character of that code |
| `succ(x)`, `pred(x)` | an ordinal value | the next, the one before |
| `odd(i)` | an integer | whether it is odd |
| `eof(f)`, `eoln(f)` | a file | chapter 9 |

An argument outside what the table gives is an error, and caught, and
so is a result that does not exist or does not fit.

`round` takes a half away from zero:

```{.pascal .run}
program rounding(output);
begin
   writeln(round(0.5):3, round(1.5):3, round(2.5):3, round(-0.5):3);
   writeln(trunc(1.9):3, trunc(-1.9):3);
   writeln(sqrt(2):10:6, 4 * arctan(1):10:6, exp(1):10:6)
end.
```

```{.output}
  1  2  3 -1
  1 -1
  1.414214  3.141593  2.718282
```

The last digit of `sin`, `cos`, `arctan`, `exp` and `ln` may depend on
the engine (section 1.7).

## Turbo Pascal's arithmetic {#turbo-arith}

Under `--tp` expressions are Turbo Pascal 5.5's.

**Operators.**  `shl` and `shr` are at level 2 with `*`, and `xor` at
level 3 with `+`.  `not`, `and`, `or` and `xor` also work on integers,
bit by bit.  A sign may follow an operator, `2 * -3`.

**Integers wrap.**  An operation is worked in the type that holds both
operands' types, and at least in 16 bits.  A result that does not fit
loses its high bits, without an error unless `{$Q+}` asks for one.  The
type the result is assigned to has no say: if *i* and *j* are of type
`integer`, `i * j` is worked in 16 bits even when it goes to a
`longint`.  `longint(i) * j` is the way to the whole product.
Constants are worked in 32 bits.

**`mod`** is the remainder of `div`, with the sign of the number
divided, and its divisor may be negative.

**`shr`** fills with zeros, within the width of its left operand.

```{.pascal .turbo .run}
program wrap;
var
   i: integer;
   l: longint;
begin
   i := 300;
   l := i * i;
   writeln(l, ' ', longint(i) * i);
   i := -16;
   writeln(i shr 2, ' ', -16 shr 2, ' ', -7 mod 3, ' ', 7 mod -3);
   writeln(6 xor 3, ' ', not 0, ' ', 1 or 6 and 3)
end.
```

```{.output}
24464 90000
16380 1073741820 -1 1
5 -1 3
```

**Type names convert.**  `byte(i)`, `longint(i)` or `char(i)` is the
value in the other type, its high bits lost if need be.  Chapter 11 has
the rest of these casts.

**Strings** are joined by `+` and compared with any of the six
operators, whatever their lengths.  A `char` is taken as a string of
one.

**Both operands** of `and` and `or` are evaluated under `{$B+}`.

**More functions**: `int` and `frac`, a real's whole part and its
fraction, as reals; `pi`; `hi`, `lo` and `swap`, the bytes of a 16-bit
number; `upcase`; `random`; `sizeof`.  Chapter 11 has them, and the
functions on strings.
