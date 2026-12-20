# Lexical elements

A C program is a sequence of characters that the compiler reads as a
sequence of tokens: keywords, identifiers, constants, string
literals and punctuators, with white space and comments between
them.  This chapter is about how the characters become tokens; what
the tokens mean is the business of the chapters that follow.

## Characters

The source is read as bytes.  The characters C is written in --
the letters, the digits, the 29 graphic characters
`! " # % & ' ( ) * + , - . / : ; < = > ? [ \ ] ^ _ { | } ~`, space,
tab, vertical tab, form feed and newline -- are those bytes in ASCII.
A line ends at a newline; a carriage return before it is white space,
so a file with DOS line ends reads the same.

Any other byte -- `@`, `$`, the backquote, a control character, or a
byte of a UTF-8 character -- may appear in a comment, in a string
literal or a character constant, or in a part of the file `#if`
leaves out, and nowhere else.  Elsewhere it is an error:

```{.c .refuse expect="stray '@' in the program"}
int main(void)
{
    return 0;
}
@ notes
```

A string or character constant that does not end on its line is
refused too (`missing terminating " character`).

Text in string literals and character constants is taken to be
UTF-8.  A narrow string holds its bytes as they are, so `"é"` is two
`char`s, and a wide string decodes them (below).

## Translation phases

The standard describes the reading in phases (C11 5.1.1.2).  The
first three are done before anything else:

1. **Trigraphs** are replaced.  Nine sequences of three characters
   stand for characters some old keyboards lacked:

   | Trigraph | For | Trigraph | For | Trigraph | For |
   |---|---|---|---|---|---|
   | `??=` | `#` | `??(` | `[` | `??/` | `\` |
   | `??)` | `]` | `??'` | `^` | `??<` | `{` |
   | `??!` | `\|` | `??>` | `}` | `??-` | `~` |

   They are replaced everywhere, in string literals and comments
   too, and the compiler warns of each, as clang does:
   `"what??!"` is `"what|"`.  A `?` before one of these characters
   is written `\?` in a literal to keep it out of a trigraph.

2. **Lines are spliced.**  A backslash at the very end of a line is
   deleted with the newline, joining the line to the next.  This
   happens before anything else looks at the text, so it joins the
   two halves of a name, a number or a string, and continues a `//`
   comment onto the next line.  The compiler still counts the lines
   as they were, for its messages and `__LINE__`.

3. **Comments are removed**, each replaced by one space, and the
   text is divided into preprocessing tokens and white space.

Preprocessing (chapter 4) follows, then adjacent string literals are
joined, and then the tokens are compiled.

```{.c .run}
#include <stdio.h>

int main(void)
{
    const char *s = "one, \
two";
    int count = 1\
2;
    // a comment that goes on \
    count = 0;
    printf("%s %d\n", s, count);
    return 0;
}
```

```{.output}
one, two 12
```

## Comments

`/*` begins a comment that runs to the next `*/`; comments do not
nest, so the first `*/` ends it.  `//` begins one that runs to the
end of the line.  Neither is recognized inside a string literal or a
character constant, and the characters of one do not begin the
other: in `a //* b */ c`, the comment is `//* b */ c`.

## Tokens

The text is divided into tokens by taking, at each point, the longest
sequence of characters that can be a token (C11 6.4p4).  So `a+++b`
is `a ++ + b`, and `x = y/*p` begins a comment.

A *preprocessing number* is read the same way: it begins with a
digit, or a `.` and a digit, and runs on through letters, digits, `_`
and `.`, and through a `+` or `-` after an `e`, `E`, `p` or `P`.
It must then be one constant whole, which is why `0x1e+1` is an
error and not `0x1e + 1`:

```{.c .refuse expect="invalid suffix '+1' on integer constant"}
int x = 0x1e+1;
```

## Identifiers

An identifier is a sequence of letters, digits and underscores that
does not begin with a digit; case matters.  A name may be up to 255
characters long, and all of them are significant; a longer name is
refused.  `$` is not a letter here (clang takes it as one).

A character outside ASCII is written in a name as a *universal
character name*: `\u` and four hexadecimal digits, or `\U` and
eight, giving its code point.  The characters allowed are those
Annex D of the standard lists -- the letters of the world's scripts,
and not punctuation -- and a combining mark may not begin a name.
The two spellings of one character are the same name:

```{.c .run}
#include <stdio.h>

int main(void)
{
    int caf\u00e9 = 3;
    int \u00e9t\u00e9 = 4;
    printf("%d %d\n", caf\U000000e9, \u00e9t\u00e9);
    return 0;
}
```

```{.output}
3 4
```

The name is not written in UTF-8 in the source (clang takes that
too; this compiler refuses it as a stray byte), and in the assembly
and object files the universal character name stays as it is
written, with `$` for its backslash: `caf\u00e9` is the symbol
`caf$u00e9`.  clang's symbol is the UTF-8 name, so an external name
of this kind does not link between the two compilers.

Names that begin with an underscore and a capital letter, or with
two underscores, are reserved for the implementation; so are those
that begin with one underscore at file scope.  The compiler's own
names are of that kind: `__S12CC__`, `__slow32__`.

## Keywords

These identifiers are keywords, and may not be used as names:

```
auto        double      int         struct      _Alignas
break       else        long        switch      _Alignof
case        enum        register    typedef     _Atomic
char        extern      restrict    union       _Bool
const       float       return      unsigned    _Complex
continue    for         short       void        _Generic
default     goto        signed      volatile    _Imaginary
do          if          sizeof      while       _Noreturn
            inline                              _Static_assert
                                                _Thread_local
```

Atomics are optional in C11, and absent here: `__STDC_NO_ATOMICS__`
is defined and there is no `<stdatomic.h>`.  `_Atomic` is taken all
the same, as a qualifier or as `_Atomic(T)`, and as a program has one
thread it changes nothing: the object is an ordinary one of its type.
So is one declared `_Thread_local`.  `_Imaginary`, also optional, is
not implemented, and is refused.  The headers `<stdalign.h>`,
`<stdbool.h>`, `<stdnoreturn.h>` and `<complex.h>` give the usual
lower-case names: `alignas`, `bool`, `noreturn`, `complex`, `I`.

The compiler also takes the GNU spellings `__inline__`, `__const`,
`__volatile__`, `__restrict`, `__signed__`, `__attribute__` (whose
contents it ignores), `__typeof__` and `__asm__` for a name given to
a declaration, which system headers use.

## Integer constants

An integer constant is decimal (`42`), octal if it begins with `0`
(`052`), or hexadecimal if it begins with `0x` or `0X` (`0x2a`).
It may end with a suffix: `u` or `U` for unsigned, `l` or `L` for
long, `ll` or `LL` for long long, in either order (`ul`, `LLU`); the
two letters of `ll` must be the same case.

Its type is the first in its list that can hold its value (C11
6.4.4.1).  With `int` and `long` 32 bits here and `long long` 64:

| Suffix | Decimal | Octal or hexadecimal |
|---|---|---|
| none | `int`, `long long` | `int`, `unsigned int`, `long long`, `unsigned long long` |
| `u` | `unsigned int`, `unsigned long long` | the same |
| `l` | `long`, `long long` | `long`, `unsigned long`, `long long`, `unsigned long long` |
| `ul` | `unsigned long`, `unsigned long long` | the same |
| `ll` | `long long` | `long long`, `unsigned long long` |
| `ull` | `unsigned long long` | the same |

(`long` comes between `int` and `long long` in every list, but as it
holds no more than `int` here, a value too big for one is too big for
the other.)  A decimal constant without `u` is never unsigned: one
too big for `int` is `long long`.  A hexadecimal or octal one becomes
unsigned first:

```{.c .run}
#include <stdio.h>

#define TYPE(x) _Generic((x), int: "int", unsigned: "unsigned", \
    long: "long", unsigned long: "unsigned long",               \
    long long: "long long",                                     \
    unsigned long long: "unsigned long long")
#define SHOW(x) printf("%-14s %s\n", #x, TYPE(x))

int main(void)
{
    SHOW(2147483647);
    SHOW(2147483648);
    SHOW(0x7fffffff);
    SHOW(0x80000000);
    SHOW(4294967296);
    SHOW(0x100000000);
    SHOW(1u);
    SHOW(1l);
    SHOW(1ull);
    SHOW(-2147483648);
    return 0;
}
```

```{.output}
2147483647     int
2147483648     long long
0x7fffffff     int
0x80000000     unsigned
4294967296     long long
0x100000000    long long
1u             unsigned
1l             long
1ull           unsigned long long
-2147483648    long long
```

The last line shows that there are no negative constants: `-` is an
operator applied to the constant `2147483648`, which is `long long`.
`INT_MIN` in `<limits.h>` is written `(-2147483647 - 1)` to stay an
`int`.

A constant too big for `unsigned long long` is an error, as is a
digit its base lacks (`08`) or a suffix not in the table (`1uu`).
Binary constants (`0b101`) are not C11, and are refused.

## Floating constants

A decimal floating constant has a fraction (`1.5`, `.5`, `5.`), an
exponent (`1e10`, `15e-1`), or both.  A hexadecimal one has a
hexadecimal fraction and a binary exponent, which it must have:
`0x1.8p1` is 1.5 x 2, or 3.  The suffix `f` or `F` makes it a
`float`, `l` or `L` a `long double`, and without one it is a
`double`.

`long double` is the same as `double` here (chapter 5), so `1.0L` and
`1.0` have the same value; they are of different types still, as
`_Generic` sees.  A decimal constant is converted to the nearest
value the type holds, exactly as `strtod` converts it, and a
hexadecimal one is exact when its digits fit:

```{.c .run}
#include <stdio.h>

int main(void)
{
    printf("%.17g %.9g\n", 0.1, 0.1f);
    printf("%a %a %g\n", 0x1.8p1, 0.75, 1e-3);
    printf("%.17g\n", 1.7976931348623157e308);
    printf("%g\n", 4.9e-324);
    return 0;
}
```

```{.output}
0.10000000000000001 0.100000001
0x1.8p+1 0x1.8p-1 0.001
1.7976931348623157e+308
4.94066e-324
```

An exponent with no digits (`1e`, `1.5e+`) is an error, and so is
any other suffix (`1.0d`, `1.0ff`).

## Character constants

A character constant is one or more characters between single
quotes: `'a'`.  Its type is `int`, and its value that of the
character as a `char`.  `char` is signed here, so a byte past 127 is
negative: `'\xff'` is -1.  A constant of more than one character is
implementation-defined (C11 6.4.4.4p10), and the compiler warns of
it; as under clang, its value is the characters' bytes with the
first in the high byte, so `'ab'` is 0x6162.

The prefixes `L`, `u` and `U` make a wide character constant, of the
types `wchar_t` (an `unsigned int` here), `char16_t` and `char32_t`
(`<uchar.h>`); its value is the character's code point.

In a character constant or a string literal, a backslash begins an
*escape sequence*:

| Escape | Meaning | Escape | Meaning |
|---|---|---|---|
| `\n` | newline, 10 | `\\` | backslash |
| `\t` | tab, 9 | `\'` | single quote |
| `\v` | vertical tab, 11 | `\"` | double quote |
| `\b` | backspace, 8 | `\?` | question mark |
| `\r` | carriage return, 13 | `\0`-`\377` | one to three octal digits |
| `\f` | form feed, 12 | `\x41` | hexadecimal digits, all that follow |
| `\a` | alert, 7 | `\u00e9`, `\U0001f600` | a universal character name |

A hexadecimal escape takes every hexadecimal digit that follows it,
and its value must fit the character type: `"\x41g"` is `Ag`, and
`"\x41b"` an error, the `b` being a digit.  A universal character
name may not name a character of the basic set (`\u0041` is an
error) other than `$`, `@` and the backquote, nor a surrogate.  In a
narrow character constant it must be one of those three, the others
being more than one `char`.  Any other character after a backslash
is not an escape: the compiler warns, and takes the character.

```{.c .run}
#include <stdio.h>

int main(void)
{
    printf("%d %d %d %d\n", 'A', '\n', '\xff', '\101');
    printf("%d %d\n", '\u0040', 'ab');
    printf("%u %u\n", (unsigned)L'\u00e9', (unsigned)U'\U0001f600');
    return 0;
}
```

```{.output}
65 10 -1 65
64 24930
233 128512
```

## String literals

A string literal is a sequence of characters between double quotes,
with the same escapes.  It is an array of `char` with a null
character after the last, so `sizeof "abc"` is 4.  Adjacent string
literals are joined into one, which is how a long one is written
across lines; the null is added after the join.

The prefix `u8` makes the characters UTF-8, which a narrow string
here is anyway, `u` an array of `char16_t` in UTF-16, `U` an array of
`char32_t`, and `L` an array of `wchar_t`, which here is UTF-32.  A
prefix on one of a series of adjacent literals applies to all of
them; two different prefixes may not be joined.

```{.c .run}
#include <stdio.h>
#include <uchar.h>

int main(void)
{
    const char *s = "one " "two " "three";
    const char16_t *w = u"\U0001f600";

    printf("%s %zu\n", s, sizeof "one " "two " "three");
    printf("%zu %zu %zu\n", sizeof "\u00e9", sizeof L"\u00e9",
           sizeof u"\u00e9");
    printf("%x %x\n", (unsigned)w[0], (unsigned)w[1]);
    return 0;
}
```

```{.output}
one two three 14
3 8 4
d83d de00
```

A string literal is not to be changed: it may share storage with
another of the same characters, and the compiler places it where the
machine does not let a program write (chapter 18), so an assignment
through a pointer to one stops the program.  An array initialized
from one (`char s[] = "abc";`) is an ordinary array, and is the way
to have a string to change.

## Punctuators

The punctuators are the operators and separators:

```
[  ]  (  )  {  }  .  ->
++  --  &  *  +  -  ~  !
/  %  <<  >>  <  >  <=  >=  ==  !=  ^  |  &&  ||
?  :  ;  ...
=  *=  /=  %=  +=  -=  <<=  >>=  &=  ^=  |=
,  #  ##
<:  :>  <%  %>  %:  %:%:
```

The last six are *digraphs*, other spellings of `[ ] { } # ##` for
keyboards without them.  Unlike trigraphs they are tokens, not
replacements, so they mean nothing inside a string literal:

```{.c .run}
%:include <stdio.h>

int main(void)
<%
    int a<:3:> = <% 1, 2, 3 %>;
    printf("%d %s\n", a<:2:>, "<::>");
    return 0;
%>
```

```{.output}
3 <::>
```
