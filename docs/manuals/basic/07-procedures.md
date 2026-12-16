# Procedures {#procedures}

A procedure is a piece of the program with a name, parameters and
variables of its own.  A `SUB` is called as a statement.  A `FUNCTION` is
called in an expression, and gives a value.  `DEF FN` is the older kind
of function, part of the main program.

Where a name is known, and `DIM SHARED`, `SHARED` and `STATIC` in
general, are in chapter 4.

## SUB {#sub}

```
SUB name [(parameter [, parameter]...)] [STATIC]
    statements
END SUB
```

Procedures are written at the main program's level, one after another,
usually after its last statement.  The main program does not run into
them: where it meets one in its way it goes on after it.

```{.basic .run}
rule 12
greet "world", 2
rule 12
END

SUB rule (n)
    PRINT STRING$(n, "-")
END SUB

SUB greet (who$, times)
    FOR i = 1 TO times
        PRINT "hello, "; who$
    NEXT
END SUB
```

```{.output}
------------
hello, world
hello, world
------------
```

There are two ways to call one, and they do the same:

```
name [argument [, argument]...]
CALL name [(argument [, argument]...)]
```

With `CALL` the arguments are in parentheses, and without it they are
not.  Parentheses round one argument without `CALL` are part of that
argument, and change how it is passed (see below).

A call stands anywhere that a statement may.  One with no arguments at
the start of a line must not be followed by a colon: `rule: PRINT` there
is the label `rule`.  `CALL rule: PRINT` is a call.

`EXIT SUB` returns at once; so does reaching `END SUB`.

The name has no type suffix, and no variable, array or constant of the
program may have it, whatever its suffix.  A label may.

## Parameters {#parameters}

A parameter is written as a variable is declared: with a suffix, with
`AS` and a type, or with neither, when its type is that of its first
letter (chapter 4).  After `AS` may be `INTEGER`, `LONG`, `SINGLE`,
`DOUBLE`, `STRING` or the name of a `TYPE`.  There may be up to 16.

The call must give as many arguments as there are parameters.

**By reference.**  An argument that is a variable is passed itself.  The
parameter is another name for it, and what the procedure gives the
parameter the variable has:

```{.basic .run}
a = 1: b = 2
exchange a, b
PRINT a; b
END

SUB exchange (x, y)
    t = x: x = y: y = t
END SUB
```

```{.output}
 2  1 
```

Such a variable must have the parameter's type exactly.  An `INTEGER`
variable for a `SINGLE` parameter is an error, `Parameter type
mismatch`; `s32bc` finds it before the program runs.

**By value.**  Anything else is computed, converted to the parameter's
type, and passed as a value: a constant, a sum, a function's result.
A variable in parentheses is such an expression, and is how to pass one
that the procedure should not change, or one of another type:

```{.basic .run}
n% = 10
CALL halve((n%))
halve (n%)
halve n% + 1
PRINT n%
END

SUB halve (x)
    x = x / 2
    PRINT x
END SUB
```

```{.output}
 5 
 5 
 5.5 
 10 
```

**Elements and fields.**  An array's element and a record's field are
passed by reference too:

```{.basic .run}
TYPE item
    count AS INTEGER
    tag AS STRING * 6
END TYPE
DIM box AS item, n(3) AS INTEGER
box.tag = "nuts"
bump box.count: bump box.count
bump n(2)
quote box.tag
PRINT box.count; n(2); box.tag; "."
END

SUB bump (k AS INTEGER)
    k = k + 1
END SUB

SUB quote (t$)
    t$ = "<" + RTRIM$(t$) + ">"
END SUB
```

```{.output}
 2  1 <nuts>.
```

A `STRING * n` variable, element or field goes to a parameter `AS
STRING`.  There is no parameter of a fixed length.

An element, a field of an element, and anything of type `STRING * n` are
passed as QBasic passes them: the value is copied to the parameter, and
copied back when the procedure returns.  This is seen only if the
procedure reaches the same thing by another name meanwhile, or if it is
passed twice.  In that case the first argument is copied back last, and
its value stays:

```{.basic .run}
DIM SHARED a(3)
a(1) = 1
change a(1)
PRINT a(1)
two a(1), a(1)
PRINT a(1)
END

SUB change (x)
    x = 5
    PRINT a(1)
END SUB

SUB two (x, y)
    x = 6: y = 7
END SUB
```

```{.output}
 1 
 5 
 6 
```

**Records.**  A record is passed by reference, to a parameter `AS` its
`TYPE`.

**Arrays.**  A parameter with `()` after its name is an array, and so is
the argument.  The whole array is passed by reference, whatever its
bounds, which `LBOUND` and `UBOUND` tell:

```{.basic .run}
DIM v(1 TO 4) AS INTEGER
fill v()
PRINT sum(v())
END

SUB fill (a() AS INTEGER)
    FOR i = LBOUND(a) TO UBOUND(a)
        a(i) = i * i
    NEXT
END SUB

FUNCTION sum (a() AS INTEGER)
    FOR i = LBOUND(a) TO UBOUND(a)
        s = s + a(i)
    NEXT
    sum = s
END FUNCTION
```

```{.output}
 30 
```

The array's type must be the parameter's.  The array must exist when it
is passed: made by a `DIM` or `REDIM`, or by having been used.  A
procedure may `REDIM` a dynamic array that it was passed (chapter 8).  A
number in the parameter's parentheses, `a(2)`, says how many dimensions
the array has, to the reader only.

## FUNCTION {#function}

```
FUNCTION name [(parameter [, parameter]...)] [STATIC]
    statements
END FUNCTION
```

The function's value is what its name was last given; 0 or an empty
string if nothing was.  Its type is that of its name: a suffix, or else
the type of its first letter where the function stands.  There is no
`AS` after the parameters.

```{.basic .run}
PRINT larger(3, 7); initials$("Grace Hopper")
END

FUNCTION larger (a, b)
    larger = a
    IF b > a THEN larger = b
END FUNCTION

FUNCTION initials$ (s$)
    k = INSTR(s$, " ")
    initials$ = LEFT$(s$, 1) + MID$(s$, k + 1, 1)
END FUNCTION
```

```{.output}
 7 GH
```

Parameters and arguments are as for a `SUB`, and a function may change
its arguments.  `EXIT FUNCTION` returns at once.

A function with no parameters is called by its name alone, with no
parentheses.  `DECLARE FUNCTION` before the call helps the reader to see
that it is not a variable; the program runs the same without it.

```{.basic .run}
DECLARE FUNCTION ticket ()
DIM SHARED last
PRINT ticket; ticket; ticket + 100
END

FUNCTION ticket
    last = last + 1
    ticket = last
END FUNCTION
```

```{.output}
 1  2  103 
```

Outside the function its name is the function and nothing else.  It
cannot be given a value there, and the same name with another suffix is
no variable.  A function cannot be called as a statement.  The exception
is a parameter or a `STATIC`, which may have the name of a function
declared or defined before it, and hides it.

A function with a suffix may be written without it: `initials(n$)` calls
`initials$`, and `initials = "x"` in its body gives it its value.

## Recursion {#recursion}

A procedure may call itself.  Each call has variables and parameters of
its own:

```{.basic .run}
move 2, "left", "right", "middle"
PRINT factorial#(20)
END

SUB move (n, from$, to$, by$)
    IF n = 0 THEN EXIT SUB
    move n - 1, from$, by$, to$
    PRINT from$; " to "; to$
    move n - 1, by$, to$, from$
END SUB

FUNCTION factorial# (n)
    IF n < 2 THEN
        factorial# = 1
    ELSE
        factorial# = n * factorial#(n - 1)
    END IF
END FUNCTION
```

```{.output}
left to middle
left to right
middle to right
 2.43290200817664D+18 
```

In a function's own body its name in an expression is a call too, with
or without parameters.  To build a value up in steps, keep it in a
variable, as `sum` does above, and give it to the name at the end.  In a
function with no parameters, `total = total + 1` calls the function
again, and again.

How deep the calls may go depends on the memory for the stack.  Past
that the program ends with `Out of stack space` (appendix A).

## Variables that stay {#static}

A procedure's variables are new at each call.  `STATIC` keeps those that
it names:

```
STATIC name[()] [AS type] [, name[()] [AS type]]...
```

The type may be any that `DIM` takes, a record and `STRING * n` among
them.  An array is named with `()` and nothing in them, and then made by
a `REDIM`:

```{.basic .run}
FOR i = 1 TO 3
    record i * 10
NEXT
END

SUB record (x)
    STATIC n AS INTEGER, kept()
    IF n = 0 THEN REDIM kept(1 TO 3)
    n = n + 1
    kept(n) = x
    FOR k = 1 TO n: PRINT kept(k); : NEXT
    PRINT
END SUB
```

```{.output}
 10 
 10  20 
 10  20  30 
```

`STATIC` at the end of the `SUB` or `FUNCTION` line keeps all the
variables of the procedure, and its arrays.  In such a procedure an
array may be made by using it, as in the main program; in any other it
must be declared, or be one that is shared or passed.

```{.basic .run}
count: count: count
CALL count: CALL count
END

SUB count STATIC
    n = n + 1
    seen(n) = n * n
    PRINT n; seen(1)
END SUB
```

```{.output}
 1  1 
 2  1 
 3  1 
 4  1 
```

The first `count:` on the line above is a label, so there are four
calls.

The variables of a `STATIC` list are the same ones in every call that is
running, when a procedure calls itself.

A name is declared before it is used, and once: in a procedure,
`SHARED` or `STATIC` for a name that has been used already, or that a
`DIM` there declares, is an error for `s32bc`.  `SHARED a()` needs an
array `a` somewhere in the main program.

## DECLARE {#declare}

```
DECLARE SUB name [([parameter [, parameter]...])]
DECLARE FUNCTION name [([parameter [, parameter]...])]
```

`DECLARE` says what a procedure is before the text comes to it.  QBasic's
editor wrote these lines at the top of every program.  None is needed:
the procedures of the whole text are known from the start.

`s32bc` holds each to its definition, as QBasic does.  It must have the
parentheses, empty if there are no parameters, and the same number of
parameters of the same types.  Their names do not matter.  `AS ANY` is
any type, and a `SUB` or `FUNCTION` that is declared and not defined does
no harm until it is used.

`DECLARE` comes before the first statement that runs.  It is not allowed
in a procedure, nor are `TYPE`, `COMMON`, `OPTION BASE`, `DEF FN` or
another `SUB` or `FUNCTION`.

```{.basic .refuse expect="declare"}
DECLARE SUB show (n AS INTEGER)
show 1.5

SUB show (n)
    PRINT n
END SUB
```

## What belongs to the program {#module-level}

Some things are the whole program's, wherever they are written.

**`DATA`** in a procedure is part of the program's one list, at its
place in the text, and `RESTORE` in any part of the program may name any
label before a `DATA`:

```{.basic .run}
DATA 1, 2
CALL show: CALL show
RESTORE words: READ a$: PRINT a$
END

SUB show
    READ n: PRINT n
    DATA 3
words:
    DATA "four"
END SUB
```

```{.output}
 1 
 2 
four
```

**Labels** are a procedure's own for jumps.  `GOTO` and `GOSUB` stay
inside the procedure, or inside the main program.  Even so,
`s32bc` refuses a label that is in the program twice, as QBasic does.

**`DEFINT`** and its like hold for the text after them, procedures
included (chapter 4).

An **`ON ERROR`** in force covers the procedures that are called, and its
handler is in the main program (chapter 13).

## DEF FN {#def-fn}

```
DEF FNname [(parameter [, parameter]...)] = expression

DEF FNname [(parameter [, parameter]...)]
    statements
    FNname = expression
END DEF
```

A function in the main program, with a name that starts with `FN`.  The
first form is one line.  The second is a block, whose value is what its
name was last given, and which `EXIT DEF` leaves.

```{.basic .run}
pi = 3.14159
DEF FNarea (r) = pi * r * r
DEF FNgrade$ (n)
    IF n < 50 THEN FNgrade$ = "fail": EXIT DEF
    FNgrade$ = "pass"
END DEF
PRINT FNarea(2); FNgrade$(49); " "; FNgrade$(50)
```

```{.output}
 12.56636 fail pass
```

It differs from a `FUNCTION` in this:

- Its parameters are always by value, and are numbers and strings, not
  arrays or records.
- Every other name in it is the main program's variable, and a change to
  it is seen there.  `STATIC` in the block form gives it variables of its
  own.  This is so also when a procedure calls it.
- It cannot call itself.

In QBasic a `DEF FN` must have been passed before the function is used.
Here it may stand anywhere in the main program, though not in a block or
a procedure.

## Ends and exits {#ends}

As in QBasic, `END SUB` and `END FUNCTION` each end either kind of
procedure, and `EXIT SUB`, `EXIT FUNCTION` and `EXIT DEF` each leave
whichever of the three they are in.  It is clearer to write the one that
belongs.

`SUB` and `FUNCTION` must be first on their line, for `s32bc`.

## Differences from QBasic {#procedure-differences}

- A procedure takes 16 parameters at most, where QBasic takes 60.
- In a program compiled by `s32bc`, a `SINGLE` field of a record is
  copied to the parameter and copied back, as an element is.  `sbasic`,
  `s32sbc` and QBasic pass the field itself.  It is seen only if the
  procedure also reaches the field by another name during the call.  The
  other types of number are passed themselves by all.
- A `FUNCTION` with a parameter of its own name is refused.  QBasic takes
  one with the same suffix.
- A `DIM` in a procedure of an array that its `STATIC` list keeps makes
  the array again when it runs again.  In QBasic it is an error then,
  `Duplicate definition`.
- `sbasic` and `s32sbc` are not strict about most of what this chapter
  forbids: names used twice, a `DECLARE` that does not match, an array
  that was never made, `name(a, b)` without `CALL`.  `s32bc` refuses
  them, as QBasic does.
- `BYVAL` and `BYREF` before a parameter are taken by `sbasic` and
  `s32sbc`, and change nothing.  QBasic has neither in a `SUB`.
