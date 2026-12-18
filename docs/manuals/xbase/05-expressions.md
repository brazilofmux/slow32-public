# Expressions

An expression is a value, a variable, a field, a function's result, or
operators joining them.  This chapter covers the operators, the order
they are applied in, how strings, dates and numbers compare, and how a
number is shown.

## Operators {#operators}

| Operator | Operands | Gives |
|----------|----------|-------|
| `+` `-` `*` `/` | numbers | sum, difference, product, quotient |
| `^` `**` | numbers | power |
| `%` | numbers | remainder (Clipper) |
| `+` | strings | the two joined |
| `-` | strings | the two joined, the first one's trailing blanks moved to the end |
| `+` `-` | a date and a number | the date so many days later or earlier |
| `-` | two dates | the days between them |
| `=` `<>` `#` `!=` `<` `>` `<=` `>=` | two values of a type | a logical |
| `==` | two values | exactly equal (Clipper) |
| `$` | strings | whether the first is in the second |
| `.NOT.` `!` | a logical | its opposite (`!` is Clipper's) |
| `.AND.` `.OR.` | logicals | both, either |

Two operands of types an operator does not join are an error ("Type
mismatch").  Comparing logical values, which dBASE III refused, is
taken: `.F.` is less than `.T.`.  Clipper's `:=`, `+=` and `++` assign
within an expression; chapter 4 has them with the variables.

### Order {#precedence}

From the first applied to the last:

1. parentheses; a function's call
2. unary `-` and `+`
3. `^` and `**`
4. `*`, `/` and `%`
5. `+` and `-`
6. comparisons and `$`
7. `.NOT.`
8. `.AND.`
9. `.OR.`

Operators of one level are applied from the left, `^` too: `2 ^ 3 ^ 2`
is `(2 ^ 3) ^ 2`, 64.  Unary minus comes before the power, as in dBASE
III: `-2 ^ 2` is 4.

```{.xbase .run}
? 2 + 3 * 4, (2 + 3) * 4, 2 ^ 3 ^ 2, -2 ^ 2
? 10 - 4 - 3, 100 / 10 / 5, 7 % 3
? .NOT. .T. .AND. .F., .T. .OR. .F. .AND. .F.
```

```{.output .interp}
  14   20      64.00          4.00
   3     2.00  1
.F. .T.
```

```{.output .compiled}
        14         20         64.00          4.00
         3          2          1
.F. .T.
```

`.AND.` and `.OR.` stop when the left operand settles the answer, so
`n > 0 .AND. 10 / n > 1` divides only when `n` is not 0.

## Comparing {#comparing}

### Strings

Strings compare byte by byte, by the codes of the characters: capitals
before small letters, and `"Z"` before `"a"`.  With `SET EXACT OFF`,
the setting at the start, `=` compares only as many characters as the
right operand has: a string equals any string it begins with, and
everything equals `""`.  `SET EXACT ON` compares the whole of both,
trailing blanks not counted.  `==` compares the whole of both, blanks
and all, whatever `SET EXACT` says:

```{.xbase .run}
? "abc" = "ab", "ab" = "abc", "abc" = "", "Z" < "a"
? "abc" = "abc  ", "abc" == "abc  "
SET EXACT ON
? "abc" = "ab", "abc" = "abc  "
```

```{.output}
.T. .F. .T. .T.
.F. .F.
.F. .T.
```

`$` asks whether its left operand is in its right one.  The empty
string is in no string, and `AT("", s)` is 0, as in dBASE III.

### Numbers and dates

Numbers compare by value.  Under the interpreter two numbers closer
than about thirteen significant digits are equal, as in dBASE III
(chapter 4 shows `0.1 + 0.2 = 0.3`); a compiled program compares them
exactly.

Dates compare by day.  The blank date is where the dialects part.
Under the interpreter it is dBASE III's unknown day: beside a date,
every comparison is false, `=` and `<>` alike; two blank dates are
equal under every comparison; a blank date plus days is blank, and a
difference with one is 0.  A compiled program counts it as a day
before every other, as Clipper does:

```{.xbase .run}
d = CTOD("03/01/24")
b = CTOD("")
? b < d, b = d, b <> d, b = b
? d - CTOD("01/01/24"), d + 1, b + 1
```

```{.output .interp}
.F. .F. .F. .T.
        60 03/02/24   /  /  
```

```{.output .compiled}
.T. .F. .T. .T.
        60 03/02/24 00/00/00
```

## How a number is shown {#numbers}

`?`, `STR()` without a width, and a report column show a number in a
width, right-aligned, with some count of decimals.  Each value carries
its own, and here the dialects differ most.

A compiled program shows a number as Clipper does: ten columns for the
integer part, and the decimals of its making.  A literal has those it
was written with; a sum has the more of its operands'; a product, the
two counts added; a quotient or a function's result, `SET DECIMALS`
(2 until set otherwise).

The interpreter shows a number as dBASE III does, and dBASE III's width
follows the expression.  A literal is as wide as it is written; a sum is
one column wider than its wider operand; a product as wide as its two
operands together, and one more; a power ten columns, less any the
left operand's decimals take.  A variable given a literal has ten
columns, as a field has its own width:

```{.xbase .run}
? 42, 3.25, 42 + 1, 42 * 3
? 7 / 2, 2 ^ 3, 2.5 ^ 2
x = 42
? x, x + 0.5
```

```{.output .interp}
42 3.25  43  126
 3.50          8.00        6.25
        42          42.5
```

```{.output .compiled}
        42          3.25         43        126
         3.50          8.00          6.25
        42         42.5
```

`SET DECIMALS TO n` gives a quotient, a power and most functions `n`
decimals (more if an operand has more); `SET FIXED ON` shows every
number with `n` decimals.

A number wider than its width loses decimals, one at a time, until it
fits; one that does not fit without them is shown in E notation, with
as many digits as the width has room for, cut and not rounded.  This
happens under the interpreter only:

```{.xbase .run .interp}
? 1234567 ^ 2
? 123456789 ^ 2
? -(123456789 ^ 2)
```

```{.output}
1524155677489
 .1524157E+17
-.15241578E+17
```

The interpreter's width is 40 columns at most, however long the
expression, and a number is shown in no more than 19 of them, with 16
decimals at most.  `STR(n, w, d)` too narrow for its number drops
decimals until it fits, in both programs; then the interpreter tries E
notation, and what still does not fit is asterisks:

```{.xbase .run}
? 2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2
? STR(123.456, 5, 2), STR(1E25, 7), STR(1E25, 5)
```

```{.output .interp}
                              1073741824
123.5  .1E+26 *****
```

```{.output .compiled}
 1073741824
123.5 ******* *****
```

### Rounding

`ROUND(n, d)` rounds to `d` places, and `STR(n, w, d)` rounds the same
way to give `w` characters.  A half rounds up under the interpreter, as
in dBASE III (`-2.5` to `-2`), and away from zero in a compiled program,
as in Clipper (`-2.5` to `-3`).  The value is a binary double, so a
decimal half is seldom exactly one: `1.005` is a little less, and
rounds down in both:

```{.xbase .run}
? STR(0.125, 5, 2), STR(1.005, 5, 2), STR(2.5, 3, 0), STR(-2.5, 3, 0)
? ROUND(2.345, 2), ROUND(-2.5, 0), ROUND(1234.5, -2)
```

```{.output .interp}
 0.13  1.00   3  -2
 2.350  -2.0  1200.0
```

```{.output .compiled}
 0.13  1.00   3  -3
         2.35         -3       1200
```

`?` itself rounds an exact half to the even digit when it drops
decimals, in both programs and in dBASE III: `1.25` shown with one
decimal is `1.2`.
