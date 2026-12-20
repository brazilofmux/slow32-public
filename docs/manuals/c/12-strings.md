# Strings and Characters

`<string.h>` (7.24) works on strings and on arrays of bytes, and
`<ctype.h>` (7.4) classifies characters and converts their case.  This
chapter takes them in that order.  Their wide-character counterparts,
`<wchar.h>` and `<wctype.h>`, are in chapter 15.

## Strings and arrays

A string is a sequence of characters ended by the first null
character, and its length is the number of characters before that
null (7.1.1).  The `str` functions work on strings and stop at the
null.  The `mem` functions work on a count of bytes and do not look for
one: a null byte among them is just another byte.

Every function in `<string.h>` treats the bytes as `unsigned char`.
So a comparison puts the byte 255 after the byte 1, whatever the
signedness of `char` (which is signed here), and a function that takes
a character as an `int` converts it first: to `unsigned char` for
`memchr` and `memset`, to `char` for `strchr` and `strrchr`.  The
argument `0x141` is `'A'`, and `0x100` is the null character.

A function that copies writes only what it is told to.  If the
destination is too small, or the source and destination overlap (for
any function but `memmove`), the behaviour is undefined.  `memmove` is
the one that copies correctly between overlapping arrays.

| Function | Does | Returns |
|---|---|---|
| `memcpy(d, s, n)` | copies `n` bytes | `d` |
| `memmove(d, s, n)` | copies `n` bytes, overlap allowed | `d` |
| `strcpy(d, s)` | copies a string and its null | `d` |
| `strncpy(d, s, n)` | copies at most `n` characters, then pads with nulls to `n` | `d` |
| `strcat(d, s)` | appends a string | `d` |
| `strncat(d, s, n)` | appends at most `n` characters and a null | `d` |
| `memset(d, c, n)` | sets `n` bytes to `c` | `d` |
| `strlen(s)` | | the length |

`strncpy` writes exactly `n` bytes.  When the source is shorter it
pads with nulls, and when the source is `n` characters or longer it
writes no null at all, which leaves the array without a terminator.
`strncat` always writes the null, so it may write `n + 1` bytes.

```{.c .run}
#include <stdio.h>
#include <string.h>

int main(void)
{
    char a[16], b[8];

    strcpy(a, "foo");
    strcat(a, "bar");
    strncat(a, "bazqux", 3);
    printf("%s %zu\n", a, strlen(a));

    memset(b, '*', sizeof b);
    strncpy(b, "ab", 5);
    printf("%d %d %d %c\n", b[2], b[3], b[4], b[5]);
    memset(b, '*', sizeof b);
    strncpy(b, "abcdefgh", 3);          /* no null written */
    printf("%.5s\n", b);

    memcpy(a, "12345678", 8);
    memmove(a + 2, a, 5);
    printf("%.8s\n", a);
    memcpy(a, "12345678", 8);
    memmove(a, a + 2, 5);
    printf("%.8s\n", a);
    return 0;
}
```

```{.output}
foobarbaz 9
0 0 0 *
abc**
12123458
34567678
```

## Comparison

`strcmp(s1, s2)` compares two strings, `strncmp(s1, s2, n)` at most
their first `n` characters, and `memcmp(s1, s2, n)` exactly `n` bytes.
Each returns a negative value, zero or a positive value as the first is
less than, equal to or greater than the second.  The order is that of
the first byte that differs, as `unsigned char`.  A string that is a
prefix of another is less than it.  Only the sign of the result is
promised; a program compares it with 0.

`strcoll(s1, s2)` compares by the current locale's collating sequence,
and `strxfrm(d, s, n)` transforms a string so that `strcmp` on two
transformed strings gives what `strcoll` gives on the originals.  In
the `"C"` locale, where every program starts, the collating sequence
is the byte order: `strcoll` is `strcmp`, and `strxfrm` copies.
`strxfrm` writes at most `n` bytes, the null included, and returns the
length of the whole transformed string, so `strxfrm(NULL, s, 0)`
measures.  Chapter 15 has the other locales.

```{.c .run}
#include <stdio.h>
#include <string.h>

static int sign(int v) { return (v > 0) - (v < 0); }

int main(void)
{
    char t[8];

    printf("%d %d %d\n", sign(strcmp("abc", "abd")),
           sign(strcmp("abc", "ab")), sign(strcmp("", "")));
    printf("%d\n", sign(strcmp("\xff", "a")));
    printf("%d %d\n", sign(strncmp("abcx", "abcy", 3)),
           sign(memcmp("ab\0c", "ab\0d", 4)));
    printf("%d\n", sign(strcoll("B", "a")));
    printf("%zu %s %zu\n", strxfrm(t, "hello", sizeof t), t,
           strxfrm(NULL, "toolong", 0));
    return 0;
}
```

```{.output}
-1 1 0
1
0 -1
-1
5 hello 7
```

## Searching

| Function | Finds | Or |
|---|---|---|
| `memchr(s, c, n)` | the first byte `c` among `n` | null |
| `strchr(s, c)` | the first character `c` | null |
| `strrchr(s, c)` | the last character `c` | null |
| `strstr(s1, s2)` | the first occurrence of the string `s2` | null |
| `strpbrk(s1, s2)` | the first character that is in `s2` | null |
| `strspn(s1, s2)` | | the length of the start made only of characters in `s2` |
| `strcspn(s1, s2)` | | the length of the start made only of characters not in `s2` |

The null that ends a string is part of it to `strchr` and `strrchr`,
so `strchr(s, '\0')` points at the end of `s`.  An empty `s2` is found
at once by `strstr`.

```{.c .run}
#include <stdio.h>
#include <string.h>

int main(void)
{
    const char *s = "hello world";

    printf("%td %td\n", strchr(s, 'o') - s, strrchr(s, 'o') - s);
    printf("%d\n", strchr(s, 'z') == NULL);
    printf("%td %td\n", strchr(s, '\0') - s, strchr(s, 0x100) - s);
    printf("%td\n", (const char *)memchr(s, 'w', 11) - s);
    printf("%td %td\n", strstr(s, "wor") - s, strstr(s, "") - s);
    printf("%td\n", strpbrk(s, "wr") - s);
    printf("%zu %zu\n", strspn("aabbc", "ab"), strcspn(s, " "));
    return 0;
}
```

```{.output}
4 7
1
11 11
6
6 0
6
4 5
```

`strtok(s, delims)` splits a string into tokens.  The first call names
the string; later calls pass a null pointer and continue where the last
stopped.  Each call skips the characters in `delims`, takes the
characters up to the next one as the token, writes a null over that
delimiter and returns the token.  When no token is left it returns a
null pointer.  The delimiters may differ from call to call.  Because
it remembers its place between calls, `strtok` can split only one
string at a time, and it changes the string it splits.

```{.c .run}
#include <stdio.h>
#include <string.h>

int main(void)
{
    char line[] = "  name = value ; size=10 ";
    char *key, *val;

    key = strtok(line, " =");
    while (key != NULL) {
        val = strtok(NULL, " =;");
        printf("[%s] [%s]\n", key, val);
        key = strtok(NULL, " =;");
    }
    return 0;
}
```

```{.output}
[name] [value]
[size] [10]
```

## strerror

`strerror(n)` returns the message for the error number `n`, the text
`perror` writes (chapter 11).  The string is the library's and must
not be changed.  For the numbers C defines, the messages are these:

| Number | `errno` name | Message |
|---|---|---|
| 0 | | `Success` |
| 33 | `EDOM` | `Numerical argument out of domain` |
| 34 | `ERANGE` | `Numerical result out of range` |
| 84 | `EILSEQ` | `Invalid or incomplete multibyte or wide character` |

The numbers and messages are Linux's, for these and for the errors
of the operating-system services (chapter 17).  A number with no message gives `Unknown error`
and the number.

## Character classes

`<ctype.h>` has twelve functions that test a character and two that
convert its case.  Each takes an `int` whose value is an `unsigned
char` or `EOF`; any other value, such as a negative `char`, is
undefined.  So a `char` from a string is converted to `unsigned char`
first:

    if (isdigit((unsigned char)*p))

Each test returns nonzero, not necessarily 1, when the character is in
its class.  In the `"C"` locale the classes are ASCII's, and no byte
from 128 to 255 is in any of them:

| Function | Is true for |
|---|---|
| `isdigit` | `0` to `9` |
| `isxdigit` | digits, `a` to `f`, `A` to `F` |
| `islower` | `a` to `z` |
| `isupper` | `A` to `Z` |
| `isalpha` | `islower` or `isupper` |
| `isalnum` | `isalpha` or `isdigit` |
| `isspace` | space, `\t`, `\n`, `\v`, `\f`, `\r` |
| `isblank` | space and `\t` |
| `iscntrl` | 0 to 31 and 127 |
| `isprint` | 32 to 126: space and the graphic characters |
| `isgraph` | 33 to 126: `isprint` but not space |
| `ispunct` | `isgraph` but not `isalnum` |

`toupper(c)` returns the upper-case letter for a lower-case one, and
`tolower(c)` the reverse.  Any other value, `EOF` included, comes back
unchanged.

The named locales are UTF-8, where a byte of 128 or more is part of a
character and never one by itself, so these classes are the same in
every locale.  Letters beyond ASCII are classified by `<wctype.h>`, on
wide characters (chapter 15).

```{.c .run}
#include <ctype.h>
#include <stdio.h>

int main(void)
{
    const char *s = "Hi, 42\t\xe9!";
    int digits = 0, alpha = 0, space = 0, punct = 0, other = 0;

    for (const char *p = s; *p; p++) {
        unsigned char c = (unsigned char)*p;

        if (isdigit(c))
            digits++;
        else if (isalpha(c))
            alpha++;
        else if (isspace(c))
            space++;
        else if (ispunct(c))
            punct++;
        else
            other++;
        putchar(toupper(c) == c ? '.' : toupper(c));
    }
    printf("\n%d %d %d %d %d\n", digits, alpha, space, punct, other);
    printf("%d %d\n", toupper(EOF), isalpha(EOF) != 0);
    return 0;
}
```

```{.output}
.I.......
2 2 2 2 1
-1 0
```

The `<ctype.h>` and `<string.h>` names are functions, so a program can
take their addresses.  Neither library defines them as macros as well.
