# Expressions {#expressions}

An expression computes a value from constants, variables, functions and
operators.  This chapter gives the operators, the order in which they
are applied, the type of what they make, and the errors they can raise.

## Arithmetic {#arithmetic}

| Operator | Makes |
|---|---|
| `a + b`, `a - b`, `a * b` | the sum, difference and product |
| `a / b` | the quotient, with its fraction |
| `a \ b` | the quotient of whole numbers, its fraction dropped |
| `a MOD b` | what `a \ b` leaves over |
| `a ^ b` | `a` to the power `b` |
| `-a` | `a` with its sign changed |
| `+a` | `a` |

```{.basic .run}
PRINT 7 / 2; 7 \ 2; 7 MOD 2; 7 ^ 2
PRINT -7 \ 2; -7 MOD 2; 7 MOD -2
```

```{.output}
 3.5  3  1  49 
-3 -1  1 
```

`\` drops the fraction towards zero, and what `MOD` leaves has the sign
of the number divided.

`\` and `MOD` work on whole numbers.  An operand with a fraction is
rounded first, a half going to the even number, and one past the range
of a LONG is the error "Overflow":

```{.basic .run}
PRINT 7.6 \ 2; 7.5 MOD 5; 6.5 MOD 5
```

```{.output}
 4  3  1 
```

**A power** may be a fraction, which takes a root, or negative.  A
negative number has no fractional powers, and zero no negative ones:
those are the error "Illegal function call".  `0 ^ 0` is 1.

```{.basic .run status="1"}
PRINT 2 ^ .5; 2 ^ -1; 0 ^ 0
PRINT (-8) ^ (1 / 3)
```

```{.output}
 1.414214  .5  1 
Error in line 2: Illegal function call
```

## The type of a result {#result-types}

The operands' types decide the type of the result, and their values and
the variable that will receive it do not:

| Operator | Operands | Result |
|---|---|---|
| `+` `-` `*` | all INTEGER | INTEGER |
| | INTEGER and LONG, or LONG | LONG |
| | INTEGER and SINGLE, or SINGLE | SINGLE |
| | a DOUBLE, or a LONG and a SINGLE | DOUBLE |
| `/` `^` | INTEGER and SINGLE only | SINGLE |
| | a LONG or a DOUBLE | DOUBLE |
| `\` `MOD` and the logical operators | all INTEGER | INTEGER |
| | any other | LONG |
| `-` (one operand) | | its operand's |

**Two INTEGERs make an INTEGER**, and a sum or a product past 32767 is
an "Overflow", even on its way to a variable that could hold it:

```{.basic .run status="1"}
i% = 200
total& = i% * i%
```

```{.output}
Error in line 2: Overflow
```

Making one operand a LONG makes the result one.  `CLNG` converts, and a
constant may carry an `&`:

```{.basic .run}
i% = 200
total& = CLNG(i%) * i%
PRINT total&; 200& * 200
```

```{.output}
 40000  40000 
```

**A float result is computed as a DOUBLE** and becomes a SINGLE when it
is stored or printed.  So the digits that a SINGLE does not keep still
count until then:

```{.basic .run}
x = 1 / 3
y# = 1 / 3
PRINT x; y#; 1 / 3#
PRINT 100000 / 3; 10000 / 3
```

```{.output}
 .3333333  .3333333333333333  .3333333333333333 
 33333.33333333334  3333.333 
```

`y#` has all its digits, although `1 / 3` is a SINGLE.  100000 is a
LONG, so the first quotient of the last line is a DOUBLE.

**Constants have types too** (chapter 3).  `.1` is the SINGLE nearest to
one tenth, and beside a DOUBLE it shows that it is not the same as
`.1#`:

```{.basic .run}
PRINT 1# + .1
PRINT 1# + .1#
IF .1 = .1# THEN PRINT "the same" ELSE PRINT "not the same"
```

```{.output}
 1.100000001490116 
 1.1 
not the same
```

## Comparisons {#comparisons}

| Operator | True when |
|---|---|
| `a = b` | they are equal |
| `a <> b` | they are not |
| `a < b` | `a` is the less |
| `a > b` | `a` is the greater |
| `a <= b` | `a` is not the greater |
| `a >= b` | `a` is not the less |

A comparison makes the INTEGER -1 when it is true and 0 when not.
Numbers of two types are compared by their values.  The operators of two
characters may be written with the characters in the other order, or
apart: `=<` and `< =` are `<=`.

**Strings** are compared character by character by their ASCII codes, so
the capitals come before the small letters.  When one string is the
beginning of the other, the shorter is the less, and a blank at the end
counts:

```{.basic .run}
PRINT 2 < 3; 2 = 2.5; "a" = "a "
PRINT "Zebra" < "apple"; "cat" < "catalog"; "10" < "9"
```

```{.output}
-1  0  0 
-1 -1 -1 
```

A number and a string cannot be compared: that is a "Type mismatch".

Comparisons go from left to right like other operators, so `1 < x < 5`
is no test for a range.  It compares -1 or 0 with 5, and is always true:

```{.basic .run}
x = 9
PRINT 1 < x < 5
PRINT 1 < x AND x < 5
```

```{.output}
-1 
 0 
```

**Equality of floats** needs care, because most decimal fractions are
not held exactly:

```{.basic .run}
t = .1
PRINT t + t + t = .3
PRINT ABS(t + t + t - .3) < .00001
```

```{.output}
 0 
-1 
```

## Logical operators {#logical}

The logical operators work on whole numbers, on all their bits at once:

| Operator | A bit of the result is 1 when |
|---|---|
| `NOT a` | the bit of `a` is 0 |
| `a AND b` | both bits are 1 |
| `a OR b` | either bit is 1, or both |
| `a XOR b` | the two differ |
| `a EQV b` | the two are the same |
| `a IMP b` | the bit of `a` is 0, or that of `b` is 1 |

An INTEGER has 16 bits and a LONG 32, and negative numbers are in two's
complement: -1 has every bit 1.  An operand with a fraction is rounded
as it is for `\`.

```{.basic .run}
PRINT 12 AND 10; 12 OR 10; 12 XOR 10
PRINT NOT 12; 12 EQV 10; 12 IMP 10
flags = &H41
IF flags AND &H40 THEN PRINT "bit 6 is on"
```

```{.output}
 8  14  6 
-13 -7 -5 
bit 6 is on
```

Since true is -1 and false is 0, the same operators combine conditions.
That works for the results of comparisons.  Other numbers count as true
when they are not 0, and two such can have no bit in common:

```{.basic .run}
a = 1: b = 2
IF a THEN PRINT "a"
IF b THEN PRINT "b"
IF a AND b THEN PRINT "both" ELSE PRINT "not both"
IF a <> 0 AND b <> 0 THEN PRINT "both"
IF NOT a THEN PRINT "not a"
```

```{.output}
a
b
not both
both
not a
```

`NOT 1` is -2, which is not 0: hence the last line.

**Both operands are always worked out.**  An `AND` whose left side is
false still computes its right side, so a test that protects another
must be an `IF` around it:

```{.basic .run}
n = 0
IF n > 0 THEN IF 10 / n > 2 THEN PRINT "large"
PRINT "done"
```

```{.output}
done
```

```{.basic .run status="1"}
n = 0
IF n > 0 AND 10 / n > 2 THEN PRINT "large"
```

```{.output}
Error in line 2: Division by zero
```

## Strings {#string-expressions}

`+` joins two strings.  The result may have 32767 characters, and one
longer is the error "Illegal function call".  A string and a number are
not joined: `STR$` makes a string of the number first.

```{.basic .run}
n = 3
PRINT "file" + LTRIM$(STR$(n)) + ".txt"
```

```{.output}
file3.txt
```

The interpreter and `s32sbc` also take `&`, which makes a string of a
number itself.  It is not in QBasic, and `s32bc` refuses it.  Blanks
around it are needed after a name, where `&` would be a type character.

```{.basic .run .any}
PRINT "file" & 3 & ".txt"
```

```{.output}
file3.txt
```

## The order of operations {#precedence}

The operators, from the first applied to the last:

| | Operators |
|---|---|
| 1 | `^` |
| 2 | `-` and `+` of one operand |
| 3 | `*` `/` |
| 4 | `\` |
| 5 | `MOD` |
| 6 | `+` `-`, and the `&` of strings |
| 7 | `=` `<>` `<` `>` `<=` `>=` |
| 8 | `NOT` |
| 9 | `AND` |
| 10 | `OR` |
| 11 | `XOR` |
| 12 | `EQV` |
| 13 | `IMP` |

Operators of one row go from left to right, `^` among them.
Parentheses come before everything.

```{.basic .run}
PRINT -2 ^ 2; 2 ^ 3 ^ 2; 2 ^ (3 ^ 2)
PRINT 12 \ 2 * 3; 12 / 2 * 3; 10 MOD 4 * 2
PRINT NOT 1 = 2; 1 OR 2 AND 4
```

```{.output}
-4  64  512 
 2  18  2 
-1  1 
```

`-2 ^ 2` is the negative of `2 ^ 2`.  `\` and `MOD` each have a row of
their own below `*`, which surprises those who know other languages:
`12 \ 2 * 3` is `12 \ 6`.

**A sign or a `NOT` after an operator** is allowed, and applies to
everything after it that its own row would: `2 ^ -2 ^ 3` is
`2 ^ (-(2 ^ 3))`, and `2 * NOT 3 + 1` is `2 * (NOT (3 + 1))`.
Parentheses make such an expression clearer.

```{.basic .run}
PRINT 2 ^ -1; 5 - -3; 2 * NOT 3 + 1
```

```{.output}
 .5  8 -10 
```

**Operands are worked out from left to right.**  That matters when a
`FUNCTION` in the expression changes a variable that is also in it, or
prints something.

```{.basic .run}
PRINT tell(1) + tell(2) * tell(3)
END

FUNCTION tell (n)
    PRINT "tell"; n
    tell = n
END FUNCTION
```

```{.output}
tell 1 
tell 2 
tell 3 
 7 
```

## Errors {#expression-errors}

| Error | Number | Raised by |
|---|---|---|
| Illegal function call | 5 | a power that does not exist, a string too long |
| Overflow | 6 | a result past its type's range; `0 / 0` |
| Division by zero | 11 | `/`, `\` and `MOD` by 0 |
| Type mismatch | 13 | a string where a number belongs, or the reverse |

`0 / 0` is an "Overflow", as it is in QBasic, and so is an INTEGER or a
LONG whose sign cannot be changed: `-a%` when `a%` is -32768.  The
quotient `a% \ b%` of the INTEGERs -32768 and -1 is a "Division by
zero", and the LONG -2147483648 divided so by -1 is itself.

`s32bc` finds a string and a number mixed when it compiles the program.

```{.basic .refuse expect="type-mismatch"}
PRINT "total" + 5
```

A float result past the range of its type is an "Overflow" when it is
stored or printed, and until then counts as larger than any number.  A
SINGLE result has the range of a DOUBLE until then.  A power of 2^32768
or more is an "Overflow" at once.  A result too small for its type is 0,
and no error.

```{.basic .run status="1"}
big = 1E+38
PRINT big * 10 / 100
PRINT big * 10
```

```{.output}
 1E+37 
Error in line 3: Overflow
```

## Differences from QBasic {#expression-differences}

QBasic worked its floats out on a processor with 80-bit registers, and
SLOW-32 has DOUBLEs of 64 bits.  Three things follow:

- The last digit of a printed DOUBLE can differ by one.
- A value past the range of a DOUBLE could come back into it within one
  expression.  `1D+200 * 1D+200 / 1D+200` is 1D+200 in QBasic, and here
  an "Overflow".
- A value too near zero for a DOUBLE is 0 here at once.

Beyond those, a LONG product of exactly -2147483648 is an "Overflow" in
QBasic, and here it is that number.  And when an expression has two
errors in it, the one reported can be the other.
