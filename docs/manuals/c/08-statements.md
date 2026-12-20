# Statements

A statement is an action, carried out in order unless a statement
says otherwise (C11 6.8).  This chapter takes the six kinds in the
standard's order: labeled, compound, expression, selection, iteration
and jump statements.  It also gives the warnings stage08 cc gives
about statements.  They are clang's default warnings, worded as
clang words them, so a program that is quiet under one compiler is
quiet under the other.

A *full expression* is one that is not part of another expression:
an expression statement, the controlling expression of an `if`,
`switch`, `while` or `do`, each of the three expressions of a `for`,
and the expression of a `return`.  Each is followed by a sequence
point, so every change it makes is complete before the next one
begins (6.8p4).

## Labeled statements

A label is an identifier and a colon before a statement.  Its scope
is the whole function, so a `goto` may name a label that comes later.
Labels have a name space of their own, and one name may not label two
statements in one function.

`case` and `default` labels belong to the innermost `switch` that
encloses them.  A `case` value is an integer constant expression.  A
`switch` may have at most one `default`, and no two `case` values may
be equal after conversion to the promoted type of the controlling
expression.  stage08 does not take GNU C's case ranges,
`case 1 ... 3:`.

C11 lets a label stand only before a statement, not before a
declaration.  C23 lets it stand before a declaration too, and both
stage08 and clang already take that.

## Compound statements

A block, `{ ... }`, is a sequence of declarations and statements in
any order (6.8.2).  It opens a scope: a name declared in it is known
from its declarator to the closing brace, and hides any outer
declaration of the same name.  An automatic object lives from the
block's entry to its exit, and is initialized each time its
declaration is reached.

A variable length array is different.  It lives from its declaration
to the end of the block, and its storage is given back when control
leaves the block, whether by reaching the `}` or by a jump out of it.

## Expression and null statements

An expression statement evaluates its expression for its side
effects and discards the value (6.8.3).  An expression whose only
effect is its value is almost always a mistake.  stage08 warns, as
clang does, when the whole statement is a comparison, or the left
operand of a comma is one:

| Statement | Warning |
|---|---|
| `a == b;` | equality comparison result unused |
| `a != b;` | inequality comparison result unused |
| `a < b;` and the other relational operators | relational comparison result unused |

A cast to `void`, `(void)(a == b);`, says the value is unwanted, and
gets no warning.

A null statement, a lone `;`, does nothing.  It serves as the body of
a loop whose work is all in its controlling expression, and to carry
a label at the end of a block.

## Selection statements

An `if` statement runs its first substatement when its controlling
expression compares unequal to 0, and otherwise its `else`
substatement, if there is one (6.8.4.1).  The expression has scalar
type: an integer, a floating value or a pointer.  An `else` belongs
to the nearest `if` that has none.

Each substatement of `if`, `switch`, `while`, `do` and `for` is a
statement, not a declaration, and stage08 refuses one there, as clang
does.  A substatement is also a block of its own (6.8.4p3), so a
compound literal or a `for` declaration in it ends with it.

```{.c .refuse expect="a declaration is not a statement"}
int f(int x)
{
    if (x)
        int y = 2;
    return 0;
}
```

A `switch` statement evaluates its controlling expression and jumps
to the `case` label whose value equals it, or else to the `default`
label, or else past the whole body (6.8.4.2).  The expression has an
integer type, and the integer promotions apply to it.  Each `case`
value is converted to the promoted type, so a `switch` on an
`unsigned char` compares as `int`, and a `case 300` there never
matches.  Control runs on from the label until a `break`, through
any later labels:

```{.c .run}
#include <stdio.h>

static int classify(unsigned char c)
{
    switch (c) {
    case 300:                   /* c is promoted to int: never */
        return 1;
    case 'a':
    case 'e':
        return 2;
    default:
        return 0;
    }
}

static int steps(int x)
{
    int r = 0;

    switch (x) {
    case 0:
        r += 1;                 /* falls through */
    case 1:
        r += 10;
        break;
    default:
        r += 100;               /* falls through */
    case 2:
        r += 1000;
    }
    return r;
}

int main(void)
{
    printf("%d %d %d\n", classify(300 & 0xff), classify('e'),
           classify('z'));
    printf("%d %d %d %d\n", steps(0), steps(1), steps(2), steps(7));
    return 0;
}
```

```{.output}
0 2 0
11 10 1000 1100
```

A jump into the body of a `switch` passes over any declarations
before the label.  The objects exist, but their initializers do not
run.  A `switch` may not jump into the scope of a variable length
array, and stage08 refuses one that would.  clang warns of an
enumeration value with no `case` in a `switch` on an enumerated type
(`-Wswitch`); stage08 does not.

## Iteration statements

`while` tests its controlling expression before each run of its body,
and `do` after it, so the body of a `do` runs at least once (6.8.5).
The expression has scalar type and the loop goes on while it compares
unequal to 0.

A `for` statement,

    for (clause-1; expression-2; expression-3) statement

runs clause-1 once, then the body while expression-2 is true, with
expression-3 after each run of the body.  Clause-1 may be a
declaration, whose scope is the rest of the `for` statement.  It may
declare only objects of automatic storage, so `static`, `extern` and
`typedef` are refused there.  An omitted expression-2 is true.
`continue` in a `for` goes to expression-3, and in a `do` to the
controlling expression:

```{.c .run}
#include <stdio.h>

int main(void)
{
    int i = 100, evens = 0, n = 0;
    unsigned char c;

    for (int i = 0; i < 3; i++) {
        int i = 7;              /* the body is a scope of its own */
        (void)i;
    }
    do {
        n++;
        if (n % 2)
            continue;           /* to the test, n < 6 */
        evens += n;
    } while (n < 6);
    for (c = 250, n = 0; c != 4; c++)
        n++;                    /* c wraps from 255 to 0 */
    printf("%d %d %d\n", i, evens, n);
    return 0;
}
```

```{.output}
100 12 10
```

A loop whose controlling expression is not a constant expression,
and whose body does no input or output, touches no `volatile` object
and does no atomic operation, may be assumed to end (6.8.5p6).
stage08 makes no use of that, but clang may.

A `while` or `for` whose body is a `;` on the same line as its `)`
may be a mistake, a stray semicolon that cuts the intended body off
the loop.  stage08 warns of it, as clang does, when the statement
after the loop looks like that body: a `{` block, or a statement that
starts in a column to the right of the loop's.  An `if` with such a
body gets the warning whenever no `else` follows.  Putting the `;` on
a line of its own says the empty body is meant.

A `=` as the whole controlling expression of an `if`, `while`, `do`
or `for` is often a `==` mistyped.  stage08 warns of it, as clang
does, unless the assignment is in parentheses of its own,
`if ((a = b))`:

```{.c .warn expect="using the result of an assignment as a condition without parentheses"}
int find(int *a, int n, int v)
{
    int i;

    for (i = 0; i < n && a[i] != v; i++);
        return i;               /* for loop has empty body */
}

int same(int a, int b)
{
    if (a = b)
        return 1;
    return 0;
}
```

## Jump statements

`goto` jumps to the named label in the same function (6.8.6.1).  It
may leave any number of blocks, giving back the storage of the
variable length arrays it leaves.  It may not jump into the scope of
one from outside, and stage08 refuses such a jump.

`continue` ends the current run of the innermost loop's body.  It is
allowed only in a loop.  `break` ends the innermost loop or `switch`,
and is allowed only in one of those.

```{.c .run}
#include <stdio.h>

static int sum(int n)
{
    int s = 0;

    for (int i = 0; i < n; i++) {
        int v[i + 1];           /* a new array each time round */

        v[i] = i;
        s += v[i] + (int)sizeof v;
        if (i == 2)
            goto out;           /* leaves the array's scope */
    }
out:
    return s;
}

int main(void)
{
    printf("%d\n", sum(5));
    return 0;
}
```

```{.output}
27
```

`return` ends the function (6.8.6.4).  With an expression, the value
is converted to the function's return type as if by assignment, so a
`double` returned from an `int` function is truncated toward zero.  A
function returning `void` may not return a value, except the value of
another `void` expression.  A function returning a value must return
one, and stage08 refuses a bare `return;` there, as clang does by
default.

```{.c .run}
#include <stdio.h>

static int whole(double d) { return d; }
static unsigned char low(int v) { return v; }
static _Bool truth(double d) { return d; }

int main(void)
{
    printf("%d %d %d\n", whole(-2.9), low(511), truth(0.25));
    return 0;
}
```

```{.output}
-2 255 1
```

If control reaches the closing `}` of a function that returns a
value, and the caller uses the value, the behaviour is undefined
(6.9.1p12).  `main` is the exception: reaching its end returns 0
(5.1.2.2.3).  stage08 warns of a function whose end can be reached,
as clang does.  It works the warning out from the statements' shape:

- a `return`, `goto`, `break` or `continue` does not complete;
- neither does a call to `exit`, `_Exit`, `quick_exit`, `abort` or
  `longjmp`, or to a function declared `_Noreturn` or
  `__attribute__((noreturn))`;
- nor does a loop whose condition is a nonzero constant or is
  omitted, unless a `break` leaves it;
- a label, `case` or `default` makes what follows it reachable again.

The message has clang's two wordings: "does not return a value" when
the function has no `return` with a value at all, and "does not
return a value in all control paths" when it has some.

```{.c .warn expect="non-void function does not return a value in all control paths"}
int sign(int x)
{
    if (x > 0)
        return 1;
    if (x < 0)
        return -1;
}
```
