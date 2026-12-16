# Data {#data}

A value is a number of one of four types or a string.  This chapter says
what each type holds, how a variable comes by its type, what a constant
is, and which parts of a program see a name.  Arrays and records are in
chapter 8.

## The types {#types}

| Type | Character | Bytes | Holds |
|---|---|---|---|
| `INTEGER` | `%` | 2 | -32768 to 32767 |
| `LONG` | `&` | 4 | -2147483648 to 2147483647 |
| `SINGLE` | `!` | 4 | about 7 digits, up to 3.402823E+38 |
| `DOUBLE` | `#` | 8 | about 16 digits, up to 1.797693134862315D+308 |
| `STRING` | `$` | its length | up to 32767 characters |

SINGLE and DOUBLE are the IEEE formats, and the nearest to zero that
they hold are about 1.4E-45 and 4.9D-324.

`LEN` of a variable says how many bytes it takes, and of a string how
many characters it has:

```{.basic .run}
a% = 1: b& = 1: c! = 1: d# = 1: e$ = "four"
PRINT LEN(a%); LEN(b&); LEN(c!); LEN(d#); LEN(e$)
```

```{.output}
 2  4  4  8  4 
```

There is no type for true and false.  A comparison gives the INTEGER -1
when it is true and 0 when not, and a condition holds when its number is
not 0.

## Variables {#variables}

A variable is made by its first use.  Until it is given a value it is 0,
or the string with no characters:

```{.basic .run}
PRINT n; "["; s$; "]"
n = n + 1
PRINT n
```

```{.output}
 0 []
 1 
```

So a name misspelled is a new variable, and no error.  `OPTION EXPLICIT`
(chapter 15) makes such a name an error.

`LET` gives a variable a value, and the word is nearly always left out.
`SWAP` exchanges two variables of the same type:

```{.basic .run}
LET a = 1
b = 2
SWAP a, b
PRINT a; b
```

```{.output}
 2  1 
```

**A number is converted** to the type of the variable it is given to.
On its way to an INTEGER or a LONG it is rounded to the nearest whole
number, and a half goes to the even one.  One too large is the error
"Overflow", and a string for a number, or a number for a string, is
"Type mismatch":

```{.basic .run}
a% = 2.5: b% = 3.5: c% = -2.6
PRINT a%; b%; c%
d! = 16777217: PRINT d!
```

```{.output}
 2  4 -3 
 1.677722E+07 
```

```{.basic .run status="1"}
a% = 32767
a% = a% + 1
```

```{.output}
Error in line 2: Overflow
```

A DOUBLE given to a SINGLE keeps only the digits that a SINGLE has.  The
other way about nothing is added, and the DOUBLE shows what the SINGLE
was:

```{.basic .run}
s = .1
d# = s
PRINT s; d#
```

```{.output}
 .1  .1000000014901161 
```

## The type of a name {#type-of-a-name}

Three things can give a name its type: a type character, a `DIM` or the
like with `AS`, and a `DEF` statement.  A name that has none of them is
a SINGLE.

**A type character** is the last character of the name.  The same
letters with another character are another variable (chapter 3).

**`DIM` name `AS` type** declares a variable, and its name needs no
character.  Several go in one statement, each with its own `AS`:

```{.basic .run}
DIM count AS INTEGER, title AS STRING, share AS DOUBLE
count = 2.6
title = "shares"
share = 1 / 3#
PRINT count; title; share
```

```{.output}
 3 shares .3333333333333333 
```

The name with its type's character is the same variable:

```{.basic .run}
DIM count AS INTEGER
count = 5
count% = count% + 1
PRINT count; count%
```

```{.output}
 6  6 
```

With any other character it is an error, which `s32bc` finds.  The
interpreter and `s32sbc` take it for another variable:

```{.basic .refuse expect="type-suffix"}
DIM count AS INTEGER
count$ = "five"
```

The declaration has to come before the first use of the name, and a name
is declared once.  The name declared has no type character: `DIM count%
AS INTEGER` is an error for `s32bc`, and the others pass over the
character.  `DIM` without `AS` declares a variable too, of the type that
its name has anyway.

`AS STRING * n` declares a string of a fixed length, n characters.
Shorter values are filled with blanks and longer ones cut.  The length
is a number or a whole-number constant:

```{.basic .run}
CONST wide = 6
DIM code AS STRING * wide
code = "ab": PRINT "["; code; "]"
code = "abcdefgh": PRINT "["; code; "]"; LEN(code)
```

```{.output}
[ab    ]
[abcdef] 6 
```

Until it is given a value such a string is n characters of `CHR$(0)`.

**`DEF` statements** give a type to every name that begins with certain
letters and has no character or `AS` of its own:

| Statement | Type |
|---|---|
| `DEFINT` | INTEGER |
| `DEFLNG` | LONG |
| `DEFSNG` | SINGLE |
| `DEFDBL` | DOUBLE |
| `DEFSTR` | STRING |

The letters are single ones and ranges, separated by commas:

```{.basic .run}
DEFINT I-N, X
DEFSTR S
i = 2.6: x = 2.6: y = 2.6: s = "text"
PRINT i; x; y; s
PRINT i%; x%; y!; s$
```

```{.output}
 3  3  2.6 text
 3  3  2.6 text
```

The second line shows that `i` is only another way to write `i%`.

A `DEF` statement counts from its place in the text on, through the
procedures that follow, and not when it is run.  One inside an `IF`
counts as well.  Most programs that use them begin with `DEFINT A-Z`,
and then write `!` or `#` where a fraction is wanted:

```{.basic .run}
DEFINT A-Z
third = 1 / 3
third! = 1 / 3
PRINT third; third!
```

```{.output}
 0  .3333333 
```

## Constants {#constants}

`CONST` gives a name to a value that does not change:

```{.basic .run}
CONST pi = 3.141592653589793#, title = "Area"
CONST true = -1, false = NOT true
CONST max = 10, last = max * 2 - 1
PRINT title; pi * 2 ^ 2; true; false; last
```

```{.output}
Area 12.56637061435917 -1  0  19 
```

The value is made of numbers, strings and earlier constants, with
comparisons and any of the operators of numbers.  `s32bc` holds a
program to what QBasic allows: no function, no `^`, and no strings
joined.  The interpreter and `s32sbc` take those too.

The value is worked out when the program is read.  If it has none, such
as `1 / 0`, or a value too large for its type, the program does not
start:

```{.basic .refuse expect="Division by zero"}
PRINT "begins"
CONST ratio = 1 / 0
```

**The type** of a constant is that of its value, and no `DEF` statement
has a part in it.  A type character in the `CONST` gives it another.
The name may be written with its type's character afterwards, or
without:

```{.basic .run}
DEFINT A-Z
CONST half = .5, size& = 100, rounded% = 2.5
PRINT half; size; size& * 1000; rounded
```

```{.output}
 .5  100  100000  2 
```

A quotient of two whole numbers is a SINGLE, so `CONST third = 1 / 3`
has 7 digits.  `1 / 3#` has 16.

A constant is read, not run.  One in a block that is never entered, or
past a `GOTO`, has its value all the same.  It must stand before its
first use in the text, and nothing can assign to it:

```{.basic .refuse expect="const-assign"}
CONST max = 10
max = 11
```

For the interpreter and `s32sbc` that is an error when the statement
runs, "Cannot reassign CONST".

## Where a name is known {#scope}

The main program, and each `SUB` and `FUNCTION`, has variables of its
own.  The same name in two of them is two variables:

```{.basic .run}
n = 1
change
PRINT n
END

SUB change
    PRINT n
    n = 5
END SUB
```

```{.output}
 0 
 1 
```

A procedure's variables are made anew at each call, 0 and empty, and are
gone when it returns.  Arrays are the same in this.

There are four ways round that.

**`DIM SHARED`**, in the main program, makes a variable that every
procedure sees.  `COMMON SHARED` does so too (chapter 14).

**`SHARED`**, in a procedure, names variables of the main program that
this procedure is to see.  One that the main program declared with `AS`
is written with `AS` here too:

```{.basic .run}
DIM SHARED total AS LONG
DIM lines AS INTEGER
add 40000
add 2
PRINT total; lines; times
END

SUB add (amount AS LONG)
    SHARED lines AS INTEGER, times
    total = total + amount
    lines = lines + 1
    times = times + 1
END SUB
```

```{.output}
 40002  2  2 
```

**`STATIC`**, in a procedure, names variables of its own that keep their
values from one call to the next:

```{.basic .run}
FOR i = 1 TO 3: count: NEXT
END

SUB count
    STATIC times AS INTEGER
    times = times + 1
    PRINT times
END SUB
```

```{.output}
 1 
 2 
 3 
```

**Parameters** pass variables to a procedure, which may change them.
Chapter 7 has those, and the rest about procedures.

A `CONST` of the main program is known in every procedure.  One in a
procedure is that procedure's, and there it takes the place of the main
program's of the same name, from where it stands.  A `DEF FN` has no
variables of its own but its parameters and those it names `STATIC`.

```{.basic .run}
CONST unit = "cm"
show
PRINT unit
END

SUB show
    PRINT unit
    CONST unit = "mm"
    PRINT unit
END SUB
```

```{.output}
cm
mm
cm
```

A parameter or a `STATIC` hides a shared variable or a constant of its
name in its procedure.  A `DIM` there of a name that the main program
shares with an `AS` type, or that is a constant, is an error for
`s32bc`.
