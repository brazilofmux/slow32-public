# Functions

A function definition gives a function's type and its body (C11
6.9.1).  This chapter covers how a function is defined and called,
which names are shared across the files of a program (linkage), the
function `main`, the specifiers `inline` and `_Noreturn`, and
functions taking a variable number of arguments (7.16).

## Definitions and parameters

A definition is written with a prototype, which names and types each
parameter in its list.  An old-style definition (C11 still allows it,
marked obsolescent) lists only the parameters' names, and declares
them between the `)` and the body:

    int scale(int n, double f) { return n * f; }   /* prototype */

    int scale(n, f)                                /* identifier list */
        int n;
        double f;
    { return n * f; }

In the old style every name in the list must be declared, once, and
nothing else may be (6.9.1p6).  An undeclared one is refused, not
taken as `int`; C99 removed implicit `int`.

A parameter declared as an array is a pointer to its element, and one
declared as a function is a pointer to the function (6.7.6.3p7-p8).
Parameters are ordinary objects, local to the call.  Their scope is
the body's outermost block, so a declaration of the same name there
is refused (6.2.1p4); an inner block may hide one.  An argument is
copied into its parameter, a structure as well as a scalar, so a
change to a parameter is not seen by the caller.  An array argument
is not copied: the parameter points at the caller's array.

## Calls

When the called function has a prototype in scope, each argument is
converted to its parameter's type as if by assignment (6.5.2.2p7).
Arguments matching `...`, and every argument when there is no
prototype, go through the default argument promotions instead: the
integer promotions, and `float` to `double`.  An old-style definition
expects its arguments promoted, so it reads a `float` parameter from
a `double` and narrows it (6.9.1p10).

The order in which the arguments and the function designator are
evaluated is unspecified, and there is a sequence point before the
call (chapter 6).  Recursion, direct or through other functions, is
allowed to any depth the stack holds, 1 MB by default (chapter 2).

```{.c .run}
#include <stdio.h>

static int kr(a, c, f)
    char c;
    float f;
    int a;
{
    return a + c + (int)(f * 10);       /* f arrived as a double */
}

static int even(int n);                 /* declared before use */
static int odd(int n) { return n == 0 ? 0 : even(n - 1); }
static int even(int n) { return n == 0 ? 1 : odd(n - 1); }

struct box { int v[3]; };

static void touch(struct box b, int a[3])
{
    b.v[0] = 99;                        /* a copy */
    a[0] = 77;                          /* the caller's array */
}

int main(void)
{
    struct box b = { { 1, 2, 3 } };
    int a[3] = { 1, 2, 3 };

    touch(b, a);
    printf("%d %d %d %d\n", kr(1, 'A', 0.5f), even(10), b.v[0], a[0]);
    return 0;
}
```

```{.output}
71 1 1 77
```

stage08 cc and clang use one calling convention, so a function
compiled by either may call one compiled by the other (chapter 2).

## Linkage

An identifier declared in more than one place names one thing when it
has linkage (6.2.2).  A function, or an object at file scope, declared
with `static` has internal linkage: it is known in this file only,
and two files may each have their own of one name.  Without `static`
it has external linkage, shared by every file of the program that
declares it.  A function declared with no storage class, or with
`extern`, takes the linkage of an earlier declaration in scope, so

    static int helper(void);
    int helper(void) { return 1; }      /* still internal */

defines a function with internal linkage.  The other order, `static`
after a declaration with external linkage, is refused.  A function
declared in a block has external linkage unless an earlier `static`
declaration is in scope; `static` on the block-scope declaration
itself is refused (6.7.1p7).

```{.c .refuse expect="static declaration of 'helper' follows non-static declaration"}
int helper(void);

static int helper(void)
{
    return 1;
}
```

A program has exactly one definition of each function and object with
external linkage that it uses, in one of its files (6.9p5).  A
function with internal linkage that is used must be defined in its
file; one that is not gets clang's warning, since the program will
not link:

    warning: function 'missing' has internal linkage but is not defined

## main

The program starts by calling `main` (5.1.2.2.1).  It returns `int`
and takes no parameters, or two, or, as on many hosted systems, three:

    int main(void)
    int main(int argc, char *argv[])
    int main(int argc, char *argv[], char *envp[])

`argc` counts the arguments, the program's name first, and
`argv[argc]` is a null pointer.  `envp` lists the environment's
`NAME=value` strings, ending with a null pointer, as `environ` does.
stage08 refuses a `main` that returns anything else or takes
parameters of other types, as clang does.  It warns, as clang does, of
one that takes a single parameter, or that is declared `static`.  A
`main` declared `inline` is refused.

Returning from `main` is calling `exit` with the value, and reaching
its closing `}` returns 0 (5.1.2.2.3).  The value becomes the exit
status of the emulator that runs the program.

```{.c .run}
#include <stdio.h>

int main(int argc, char *argv[], char *envp[])
{
    printf("%d %d %d\n", argc >= 1, argv[argc] == NULL, envp != NULL);
    return 0;
}
```

```{.output}
1 1 1
```

## inline

`inline` suggests that calls to a function be as fast as possible
(6.7.4).  stage08 inlines small functions whether or not they say it,
and may leave a call to an `inline` one, so it changes no program's
behaviour.  It does decide which file provides the function.

A function declared `static inline` is an ordinary function with
internal linkage.  A function with external linkage whose every
declaration in a file says `inline`, and none `extern`, has an
*inline definition* there (6.7.4p7).  That definition is for this
file's calls only and provides no symbol to the program. Another
file, the one with a declaration without `inline` or with `extern`,
provides the *external definition*.  The usual arrangement is a
header holding the inline definition, and one file adding the
external one:

    /* square.h */
    inline int square(int x) { return x * x; }

    /* square.c */
    #include "square.h"
    extern int square(int);             /* the external definition */

An inline definition may not define a modifiable object with static
storage, since each file using it would have its own copy; stage08
warns of one, as clang does.  An inline function that is used must
be defined in the same file.  A declaration with no definition gets
clang's warning:

    warning: inline function 'square' is not defined

## _Noreturn

`_Noreturn` on a function says that it never returns to its caller
(6.7.4p8).  `<stdnoreturn.h>` spells it `noreturn`.
`__attribute__((noreturn))` says the same, before the declaration or
after it.  `exit`, `_Exit`, `quick_exit`, `abort` and `longjmp` are
such functions.

stage08 uses the promise to see that a call to one ends a path, when
it decides whether a function's end can be reached (chapter 8).  A
`_Noreturn` function that does return is undefined.  stage08 warns,
as clang does, at each `return` in one, and at its closing `}` when
that can be reached:

```{.c .warn expect="function declared 'noreturn' should not return"}
#include <stdlib.h>

_Noreturn void stop(int code)
{
    if (code)
        exit(code);
}
```

## Variable arguments

A function whose prototype ends in `, ...` takes any number of
further arguments, of any types, after the named ones.  `<stdarg.h>`
reads them (7.16):

| Macro | Does |
|---|---|
| `va_list ap;` | holds the position in the arguments |
| `va_start(ap, last)` | starts after `last`, the final named parameter |
| `va_arg(ap, T)` | the next argument, read as type `T`, and moves on |
| `va_copy(dest, src)` | a second position, where `src` is |
| `va_end(ap)` | ends the use of `ap` |

At least one parameter is named before `...`.  `va_start` is refused
in a function without `...`.  Each `va_start` or `va_copy` is matched
by a `va_end` in the same function.  A `va_list` may be passed to
another function, as `vprintf` takes one; the caller then uses it no
further, except for `va_end`.

The arguments arrive promoted, so `T` is a promoted type: `int` for a
`char`, `short` or `_Bool` argument, `double` for a `float` one.
Reading one as the unpromoted type is undefined.  stage08 warns of
`va_arg(ap, char)` and the like, as clang does.  A structure may be
passed and read whole, or a member taken at once.

```{.c .run}
#include <stdarg.h>
#include <stdio.h>

struct pair { short a; char tag; };

static double total(int n, ...)
{
    va_list ap, again;
    double sum = 0;

    va_start(ap, n);
    va_copy(again, ap);
    for (int i = 0; i < n; i++) {
        switch (i % 3) {
        case 0: sum += va_arg(ap, int); break;
        case 1: sum += va_arg(ap, double); break;
        case 2: sum += va_arg(ap, struct pair).a; break;
        }
    }
    sum += va_arg(again, int) * 1000;   /* the first, again */
    va_end(again);
    va_end(ap);
    return sum;
}

static int say(const char *fmt, ...)
{
    va_list ap;
    int n;

    va_start(ap, fmt);
    n = vprintf(fmt, ap);               /* the list passed on */
    va_end(ap);
    return n;
}

int main(void)
{
    struct pair p = { 7, 'p' };
    char c = 'A';
    float f = 0.25f;

    printf("%g\n", total(6, 1, 2.5, p, c, f, p));
    say("%c %g %d\n", c, f, p.a);       /* promoted to int, double */
    return 0;
}
```

```{.output}
1082.75
A 0.25 7
```
