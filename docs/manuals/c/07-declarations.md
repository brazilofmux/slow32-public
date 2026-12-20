# Declarations

A declaration says what an identifier means: an object, a function,
a type, a tag, an enumerator (C11 6.7).  It is a list of specifiers
-- a storage class, the type, its qualifiers, function specifiers,
an alignment -- and then declarators, each of which names one
identifier and builds its type from the specifiers' type.  This
chapter takes the parts in the standard's order and ends with the
declarations at file scope (6.9).  Functions themselves, linkage
across files, `inline` and `_Noreturn` are chapter 9's.

## Storage classes

At most one storage class is given, except that `_Thread_local` may
go with `static` or `extern` (6.7.1).

| Specifier | At file scope | In a block |
|---|---|---|
| none | external linkage, static storage | automatic storage |
| `static` | internal linkage | static storage, no linkage |
| `extern` | the linkage already given, else external | as at file scope |
| `auto` | not allowed | automatic (the default) |
| `register` | not allowed | automatic; its address may not be taken |
| `_Thread_local` | static storage, one copy per thread | only with `static` or `extern` |
| `typedef` | a type name, not an object (below) | the same |

An object of static storage lives as long as the program and is
initialized once, before `main`, by constant expressions only; with
no initializer it is zero.  An automatic object lives in its block,
from the entry, and is initialized each time its declaration is
reached; with no initializer its value is indeterminate.  A program
has one thread here, so `_Thread_local` makes an ordinary object of
static storage (chapter 3), and `register` changes nothing but the
rule about `&`.

An identifier declared `static` at file scope and then again with no
storage class would have both linkages, which is undefined (6.2.2p7);
stage08 refuses it, as clang does.  Declared again with `extern`, it
keeps its internal linkage (6.2.2p4).

```{.c .refuse expect="non-static declaration follows static declaration"}
static int count;
int count;
```

## Type qualifiers

`const` says an object is not changed through this name: an attempt
to assign to it is refused.  Changing a `const` object through a cast
pointer is undefined (6.7.3p6); one of static storage, at file scope
or `static` in a block, is put in read-only data, so the store
faults (chapter 1, W^X).  `volatile` says each
read and write in the program happens as written, in its order; the
compiler keeps every one.  `restrict` on a pointer promises that what
it points to is reached only through it while it is in scope (6.7.3.1);
stage08 does not use the promise.  `_Atomic` is taken and changes
nothing (chapter 3).  A qualifier given twice is given once (6.7.3p5).

The qualifiers of a parameter declared as an array, inside its first
brackets, are those of the pointer it becomes: `int a[const 4]` is
`int *const a`.  `static` there, `int a[static 4]`, promises at least
four elements, which SLOW-32 has no use for.

## Structures and unions

A structure's members are laid out in order, each at the next offset
its alignment allows, and the structure's size is rounded up to its
strictest member's alignment; a union's members all start at 0 and
its size is its largest member's, rounded likewise (6.7.2.1).  The
alignments are chapter 5's.  Bit-fields are packed into units of
their declared type, low bits first, and a field that would cross a
unit boundary starts the next unit; a bit-field of width 0 ends the
current unit (chapter 5).  Under `#pragma pack` (chapter 4) no member
is aligned to more than the pragma's value, and a bit-field takes the
next free bit whatever it crosses: `unsigned char a : 7; unsigned b :
32;` puts `b` in bits 7 to 38, five bytes, as clang does.

A member of structure or union type declared with no name, and
spelled `struct { ... }` or `union { ... }` with no tag, is an
anonymous member: its members are members of the one that contains
it (6.7.2.1p13).  The last member of a structure with more than one
named member may be an array of no size, a flexible array member:
the structure's size leaves it out, and storage allocated beyond the
structure holds its elements.

```{.c .run}
#include <stdio.h>
#include <stddef.h>
#include <stdalign.h>

struct packet {
    char kind;
    union { int i; float f; };          /* anonymous */
    struct { short lo, hi; };
    unsigned flags : 3, : 0, mode : 2;
    alignas(8) char tag;
    int data[];                         /* flexible */
};

int main(void)
{
    struct packet p = { .kind = 'k', .f = 1.5f, .hi = 7, .mode = 3 };

    printf("%zu %zu %zu %zu\n", sizeof p,
           offsetof(struct packet, tag),
           offsetof(struct packet, data), alignof(struct packet));
    printf("%c %g %d %d\n", p.kind, p.f, p.hi, p.mode);
    return 0;
}
```

```{.output}
32 24 28 8
k 1.5 7 3
```

A member declaration with a tag or a typedef name and no declarator,
`struct inner;`, declares nothing (6.7.2.1p2).  stage08 warns and
passes over it, as clang does; it is not Microsoft's anonymous member
of a tagged type.

```{.c .warn expect="declaration does not declare anything"}
struct inner { int x; };
struct outer { struct inner; int y; };

int size(void)
{
    return sizeof(struct outer);        /* 4 */
}
```

## Enumerations

An enumeration's constants have type `int`, and each value must be
representable as one (6.7.2.2p2): clang takes a larger value as an
extension, and stage08 refuses it.  A constant with no value is one
more than the one before.  The enumerated type itself is `unsigned
int` when no constant is negative and `int` otherwise, as clang
chooses; either way it is 4 bytes.

An enumerator is an ordinary identifier, so it may not be declared
twice in one scope, or as an enumerator and a variable there (6.7p3);
an inner block may declare either name again.

```{.c .run}
#include <stdio.h>

enum light { RED, AMBER = 5, GREEN };
enum sign { MINUS = -1, PLUS = 1 };

#define KIND(x) _Generic((x), unsigned: "unsigned", int: "int")

int main(void)
{
    enum light l = GREEN;
    enum sign s = MINUS;

    printf("%d %s %s %zu\n", l, KIND(l), KIND(s), sizeof l);
    {
        int RED = 9;                    /* another scope */
        printf("%d\n", RED);
    }
    return 0;
}
```

```{.output}
6 unsigned int 4
9
```

```{.c .refuse expect="redefinition of enumerator"}
enum colour { RED, GREEN, RED };
```

## Alignment

`_Alignas` (or `alignas`, from `<stdalign.h>`) gives an object or a
member a stricter alignment than its type's: a power of two, or the
alignment of a named type (6.7.5).  It may not make one less strict,
and it may not be given to a bit-field, a parameter, a typedef or a
`register` object.  A structure with such a member is aligned as
strictly as the member.  The stack is aligned to 4 bytes, so an
automatic object aligned to more is placed by aligning its address at
run time.  stage08 cc does not do so for a variable length array, or in
a function with a variable argument list: it refuses `_Alignas` on the
one, and a local aligned to more than 4 in the other.

## Declarators

A declarator is read from the name outwards: the suffixes `[]` and
`()` first, then the `*` prefixes, with parentheses to group them
otherwise (6.7.6).  `int *a[3]` is an array of three pointers; `int
(*p)[3]` is a pointer to an array of three.  `double (*pick(int))(double)`
is a function taking an `int` and returning a pointer to a function
taking a `double` and returning a `double`, and a pointer to such a
function needs one more pair:

```{.c .run}
#include <stdio.h>

static double halve(double x) { return x / 2; }
static double triple(double x) { return x * 3; }

static double (*pick(int n))(double)
{
    return n ? triple : halve;
}

/* the same type, in two steps */
typedef double (*scale_t)(double);
typedef scale_t (*picker_t)(int);

static double use(double (*(*cb)(int))(double), int n)
{
    return cb(n)(9);
}

struct ops {
    double (*(*mm)(int))(double);
    int (*table[2])(int);
};

static int twice(int x) { return 2 * x; }
static int negate(int x) { return -x; }

int main(void)
{
    picker_t p = pick;
    struct ops o = { pick, { twice, negate } };

    printf("%g %g\n", p(0)(8), use(pick, 1));
    printf("%g %d %d\n", o.mm(0)(5), o.table[0](4), o.table[1](4));
    return 0;
}
```

```{.output}
4 27
2.5 8 -4
```

Each declarator of a list builds on the specifiers alone: `int *p,
q;` makes `q` an `int`.  A function may not return an array or a
function, and an array's element may not be a function (6.7.6.2p1,
6.7.6.3p1); pointers to them are what is meant.

## Arrays

An array's size is an integer constant expression greater than zero
(6.7.6.2p1).  GNU C's `[0]` is taken with a warning, as clang takes
it, for a member or an automatic array: an array of no bytes, as the
last member of a structure the old spelling of a flexible array
member.  An object of static storage with no bytes is refused, which
clang allows.  The size may be left out
when an initializer gives it, for a parameter, for the last member of
a structure, and in a declaration another completes; until then the
array is incomplete, and `sizeof` may not be applied to it.

In a block, an array whose size is not a constant is a variable
length array: the size is computed when the declaration is reached,
and `sizeof` of it is computed then too (6.7.6.2p4).  It may not be
`static` or `extern`, have an initializer, or be at file scope or a
member.  In a prototype, `[*]` stands for such a size.

```{.c .run}
#include <stdio.h>

static int fill(int n)
{
    int squares[n];

    for (int i = 0; i < n; i++)
        squares[i] = i * i;
    return squares[n - 1] + (int)sizeof squares;
}

static int last(int rows, int cols, int a[rows][cols])
{
    return a[rows - 1][cols - 1];
}

int main(void)
{
    int grid[2][3] = { { 1, 2, 3 }, { 4, 5, 6 } };

    printf("%d %d\n", fill(5), last(2, 3, grid));
    return 0;
}
```

```{.output}
36 6
```

## Type names and typedef

A type name is a declaration of no identifier, as a cast or `sizeof`
or `_Alignof` takes it: `int (*)[3]`, `double (*(*)(int))(double)`
(6.7.7).  `typedef` declares an identifier as a type name instead of
an object, and a typedef of the same type may be declared again
(6.7.8p3).  A typedef of an array type keeps every dimension, and an
array of it is an array of arrays:

```{.c .run}
#include <stdio.h>

typedef int matrix[2][3];
typedef int row[3];
typedef row pair[2];

union view { matrix m; int flat[6]; };

static int corner(matrix m) { return m[1][2]; }

int main(void)
{
    matrix a = { { 1, 2, 3 }, { 4, 5, 6 } };
    pair b = { { 0 }, { 7, 8, 9 } };
    matrix many[2];
    union view v = { .flat = { 0, 1, 2, 3, 4, 5 } };

    many[1][1][2] = 42;
    printf("%zu %zu %zu\n", sizeof a, sizeof b, sizeof many);
    printf("%d %d %d %d\n", corner(a), b[1][1], many[1][1][2],
           v.m[1][0]);
    return 0;
}
```

```{.output}
24 24 48
6 8 42 3
```

## Initialization

An initializer is an expression, or a list in braces (6.7.9).  For
an object of static storage each expression is constant; for an
automatic one, anything.  A list initializes the members or elements
in order, and a designator, `.name` or `[index]`, moves to the one it
names, the list going on from there.  What is left out is zero, as an
object of static storage is.  Braces inside the list may be left out,
and the elements are taken by the members in order.  An array of
characters may be initialized by a string literal, its terminating
null left out if there is no room for it.  A union's list initializes
its first member, or the member a designator names; a later
designator in the same list initializes that member instead
(6.7.9p17).  An array of unknown size has as many elements as its
initializer gives.

```{.c .run}
#include <stdio.h>

struct point { int x, y; };
union number { int i; float f; };

int main(void)
{
    int sparse[] = { [4] = 16, [1] = 1, 2 };
    struct point line[2] = { 1, 2, 3 };
    char word[8] = "abc";
    char exact[3] = "abc";
    union number n = { .f = 0.5f };
    struct { int a, b[2]; } nest = { 1, 2, 3 };

    printf("%zu %d %d %d\n", sizeof sparse, sparse[1], sparse[2],
           sparse[4]);
    printf("%d %d %d\n", line[1].x, line[1].y, nest.b[1]);
    printf("%d %zu %.3s %g\n", word[5], sizeof exact, exact, n.f);
    return 0;
}
```

```{.output}
20 1 2 16
3 0 3
0 3 abc 0.5
```

## Static assertions

`_Static_assert(constant-expression, string-literal);` is a
declaration of nothing, at file scope, in a block or among a
structure's members (6.7.10).  When the expression is 0 the
translation fails with the string as its message.  `<assert.h>`
names it `static_assert`.

```{.c .refuse expect="static assertion failed: need 32-bit ints"}
_Static_assert(sizeof(int) == 8, "need 32-bit ints");
```

## External definitions

At file scope a function with a body, or an object with an
initializer, is an external definition (6.9).  An object declared
with no initializer and no storage class, or `static`, is a tentative
definition: if nothing else in the file defines it, it is defined
there as zero (6.9.2).  So `int u; int u = 4; int u;` is one object,
4.  A tentative definition of an array with no size gets one element,
and stage08 and clang warn of it; with `static` it is refused, since
an object with internal linkage must have a complete type there
(6.9.2p3).

```{.c .warn expect="tentative array definition assumed to have one element"}
int table[];

int first(void)
{
    return table[0];
}
```

A program has one external definition of each identifier with
external linkage that it uses, across all its files (6.9p5).
