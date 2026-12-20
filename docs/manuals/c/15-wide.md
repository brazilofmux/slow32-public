# Locales and Wide Characters

This chapter covers four headers:
- `<locale.h>` (7.11) chooses a locale: the encoding of characters, the
  decimal point, and the other conventions that differ between
  cultures.
- `<wchar.h>` (7.29) is the library for wide characters, which hold
  one character each however it is encoded.
- `<wctype.h>` (7.30) classifies and maps them.
- `<uchar.h>` (7.28) converts UTF-16 and UTF-32 code units.

It also covers the multibyte functions of `<stdlib.h>` (7.22.7, 7.22.8).

## Locales

`setlocale(category, name)` sets part of the program's locale, or all
of it, and returns the name of the locale now in effect.  When the
locale cannot be set it returns a null pointer and changes nothing.
With a null name it only reports.  The categories are:

| Category | What it changes |
|---|---|
| `LC_COLLATE` | `strcoll`, `strxfrm`, `wcscoll` and `wcsxfrm` |
| `LC_CTYPE` | the multibyte encoding and the wide-character functions |
| `LC_MONETARY` | `localeconv`'s monetary fields |
| `LC_NUMERIC` | the decimal point of `printf`, `strtod` and the rest |
| `LC_TIME` | `strftime` and `wcsftime` |
| `LC_ALL` | all of them |

A program starts in the `"C"` locale, as if it had called
`setlocale(LC_ALL, "C")` (7.11.1.1p4).  The names a program can ask for:
- `"C"` and its other name, `"POSIX"`.
- `"C.UTF-8"` (or `"C.utf8"`), the C locale with UTF-8 as its
  encoding.
- `""`, the environment's locale, taken as POSIX takes it: the
  variable `LC_ALL` if it is set, else the category's own variable
  (`LC_CTYPE` and so on), else `LANG`, else `"C"`.  If one category's
  name cannot be set, none is.

Other names, `"de_DE.UTF-8"` and the like, need the named locales, an
object of CLDR's data that a clang-built program can link
(`locales.s32o`).  Without it, as under stage08, those names are
refused.  So `setlocale(LC_ALL, "")` returns a null pointer when the
environment names such a locale.

When the categories have different locales, `setlocale(LC_ALL, NULL)`
returns them all, `"LC_COLLATE=C;LC_CTYPE=C.UTF-8;..."` in that order,
and `setlocale(LC_ALL, ...)` takes that string back.

```{.c .run}
#include <locale.h>
#include <stdio.h>
#include <string.h>

int main(void)
{
    char saved[200];
    const char *r;

    printf("%s\n", setlocale(LC_ALL, NULL));
    printf("%s\n", setlocale(LC_CTYPE, "C.UTF-8"));
    strcpy(saved, setlocale(LC_ALL, NULL));
    printf("%.36s\n", saved);
    setlocale(LC_ALL, "C");
    setlocale(LC_ALL, saved);
    printf("%s\n", setlocale(LC_CTYPE, NULL));
    r = setlocale(LC_ALL, "xx_YY.UTF-8");
    printf("%s %s\n", r ? r : "(null)", setlocale(LC_TIME, NULL));
    return 0;
}
```

```{.output}
C
C.UTF-8
LC_COLLATE=C;LC_CTYPE=C.UTF-8;LC_MON
C.UTF-8
(null) C
```

`LC_MESSAGES` is POSIX's, not C's; it is there for programs that ask.

`localeconv()` returns a `struct lconv` describing the numeric and
monetary conventions.  In the C locale `decimal_point` is `"."`.  The
other strings are empty, and the `char` members are `CHAR_MAX`, for
"not available" (7.11.2.1).  `"C.UTF-8"` is the C locale in all of
this.

## Multibyte characters

A multibyte character is a sequence of bytes that stands for one
character.  Which sequences there are is `LC_CTYPE`'s choice:
- In `"C"` and `"POSIX"` every character is one byte, ASCII.  A byte
  past 0x7F is no character, an encoding error, as in glibc.
- In `"C.UTF-8"` (and every named locale) the encoding is UTF-8.  It is
  checked strictly: an overlong form, a surrogate (U+D800 to U+DFFF) or
  a value past U+10FFFF is an encoding error.

`MB_CUR_MAX`, the most bytes a character takes in the current locale,
is 1 in `"C"` and 4 in the UTF-8 locales.  `MB_LEN_MAX`, in `<limits.h>`,
the most in any locale, is 4.  Neither encoding has shift states.

The conversions of `<stdlib.h>`:
- `mblen(s, n)` gives the length of the character at `s`.
- `mbtowc(&wc, s, n)` converts the character at `s` to a wide character.
- `wctomb(s, wc)` converts the other way, writing at most `MB_CUR_MAX`
  bytes.
- `mbstowcs` and `wcstombs` convert whole strings.

Each returns -1 on an encoding error; `mbstowcs` and `wcstombs` return
`(size_t)-1`.  With a null destination, `mbstowcs` and `wcstombs` count
without converting.

The restartable forms of `<wchar.h>`, `mbrtowc`, `wcrtomb`, `mbrlen`,
`mbsrtowcs` and `wcsrtombs`, keep a character begun and not finished in
an `mbstate_t`.  So a program can feed them bytes as they come.  An
all-zero `mbstate_t` is the initial state, which `mbsinit` tests for.
`mbrtowc` returns:
- the number of bytes it used;
- 0 for the null character;
- `(size_t)-2` when the bytes so far begin a character but do not end
  one;
- `(size_t)-1`, with `errno` set to `EILSEQ`, on an encoding error.

```{.c .run}
#include <errno.h>
#include <locale.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>

int main(void)
{
    const char *s = "caf\xc3\xa9 \xe2\x82\xac";      /* "café €" */
    wchar_t w[16];
    char back[16];
    mbstate_t st;
    size_t n, i;

    errno = 0;
    printf("C: %d %d\n", (int)MB_CUR_MAX, (int)mbstowcs(NULL, s, 0));
    setlocale(LC_CTYPE, "C.UTF-8");
    n = mbstowcs(w, s, 16);
    printf("UTF-8: %d %d:", (int)MB_CUR_MAX, (int)n);
    for (i = 0; i < n; i++)
        printf(" %x", (unsigned)w[i]);
    printf("\n%d %s\n", (int)wcstombs(back, w, sizeof back), back);

    memset(&st, 0, sizeof st);              /* "€" a byte at a time */
    for (i = 0; i < 3; i++)
        printf("%d ", (int)mbrtowc(w, "\xe2\x82\xac" + i, 1, &st));
    printf("%x\n", (unsigned)w[0]);
    errno = 0;
    printf("%d %d\n", mblen("\xed\xa0\x80", 3), errno == EILSEQ);
    return 0;
}
```

```{.output}
C: 1 -1
UTF-8: 4 6: 63 61 66 e9 20 20ac
9 café €
-2 -2 1 20ac
-1 1
```

The third call returns 1, the bytes that completed the character in
that call.  The last line is a surrogate, which UTF-8 cannot carry.

## Wide characters

`wchar_t` is `unsigned int`, 32 bits.  In the UTF-8 locales a wide
character's value is its Unicode code point.  In `"C"` the wide
characters are ASCII's, with the same values.  `wint_t` is `unsigned
int` too, and `WEOF` is `(wint_t)-1`; `WCHAR_MIN` and `WCHAR_MAX` are 0
and 4294967295.

A character constant or string literal with a prefix is wide (6.4.4.4,
6.4.5):

| Prefix | Element type | Encoding |
|---|---|---|
| none, `u8` | `char` | UTF-8 |
| `L` | `wchar_t` | UTF-32 |
| `U` | `char32_t` | UTF-32 |
| `u` | `char16_t` | UTF-16, surrogate pairs past U+FFFF |

Source files are read as UTF-8.  A character in a literal can be
written as itself or as a universal character name, `é` or
`\U0001F600`.  `__STDC_UTF_16__` and `__STDC_UTF_32__` are defined;
`__STDC_ISO_10646__` is not.  Universal character names may also
appear in identifiers (6.4.2.1); UTF-8 written directly in an
identifier is refused by stage08 and taken by clang.

When adjacent literals are joined and one has a prefix, the result is
wide (6.4.5p5).  Each character of an unprefixed piece becomes one
wide character, and each byte written as an escape becomes the code
unit of that value.  `L` with `u` or `U`, and `u8` with any wide
prefix, cannot be joined; both compilers refuse them.

```{.c .run}
#include <stdio.h>
#include <uchar.h>
#include <wchar.h>

static void units(const char *what, const void *p, int size, int n)
{
    int i;

    printf("%-6s", what);
    for (i = 0; i < n; i++)
        printf(" %x", size == 2 ? ((const char16_t *)p)[i]
                                : ((const char32_t *)p)[i]);
    printf("\n");
}

int main(void)
{
    static const wchar_t joined[] = L"x" "é\xff";

    units("L", L"é€", 4, 3);
    units("u", u"\U0001F600", 2, 3);
    units("U", U"\U0001F600", 4, 2);
    units("join", joined, 4, 4);
    printf("%d %d %d\n", (int)sizeof("é"), (int)sizeof(L"é"),
           (int)sizeof(u"é"));
    printf("%x %x\n", (unsigned)L'é', (unsigned)u'€');
    return 0;
}
```

```{.output}
L      e9 20ac 0
u      d83d de00 0
U      1f600 0
join   78 e9 ff 0
3 8 4
e9 20ac
```

### <wchar.h>

`<wchar.h>` has a wide counterpart of most of `<string.h>`, `<stdlib.h>`'s
conversions and `<stdio.h>`'s I/O:
- `wcscpy`, `wcslen`, `wcscmp`, `wcschr`, `wcsstr`, `wcstok`, `wmemcpy`,
  `wmemset` and the rest work as their narrow namesakes do, on
  `wchar_t`.  Comparison is by `wchar_t` value, which is unsigned.
  `wcstok` takes a third argument where `strtok` keeps its place
  itself.
- `wcstol`, `wcstoul`, `wcstoll`, `wcstoull`, `wcstod`, `wcstof` and
  `wcstold` read numbers as the `strto` functions do (chapter 13).
- `wcscoll` and `wcsxfrm` collate as `strcoll` and `strxfrm` do;
  `wcsftime` formats a time as `strftime` does.

The formatted I/O functions, `wprintf`, `fwprintf`, `swprintf`, `wscanf`
and the rest, take wide formats.  In them `%s` and `%c` are narrow,
converted to wide, and `%ls` and `%lc` wide.  In the narrow `printf`,
`%ls` and `%lc` convert wide characters to multibyte, by `LC_CTYPE`.
`%ls`'s precision counts bytes there, and only whole characters are
written.  A character the encoding cannot hold is an encoding error:
`printf` returns -1 and `errno` is `EILSEQ`.

`swprintf(s, n, ...)` returns a negative value, not the length it
needed, when the output does not fit in `n` wide characters (7.29.2.3).

```{.c .run}
#include <locale.h>
#include <stdio.h>
#include <wchar.h>

int main(void)
{
    wchar_t w[40], *save, *tok;
    int r;

    setlocale(LC_CTYPE, "C.UTF-8");
    r = swprintf(w, 40, L"%ls|%5.1f|%s|%lc", L"été", 2.25, "nb",
                 (wint_t)0x20ac);
    printf("%d [%ls] %d\n", r, w, (int)wcslen(w));
    printf("%d\n", swprintf(w, 4, L"%s", "too long"));
    printf("[%.3ls] [%5ls]\n", L"éé", L"ab");
    printf("%ld %g\n", wcstol(L"  -0x1F", NULL, 0),
           wcstod(L"2.5e2", NULL));
    wcscpy(w, L"one, two,,three");
    tok = wcstok(w, L", ", &save);
    for (; tok; tok = wcstok(NULL, L", ", &save))
        printf("<%ls>", tok);
    printf("\n");
    return 0;
}
```

```{.output}
14 [été|  2.2|nb|€] 14
-1
[é] [   ab]
-31 250
<one><two><three>
```

`2.25` printed as `2.2`: a tie, rounded to even.  `%.3ls` of `"éé"`
writes one `é`, as a second would need four bytes.

### Wide streams

A stream has an orientation: none when it is opened, then byte or
wide from the first I/O on it (7.21.2).  `fwide(stream, mode)` sets it
when `mode` is not zero and the stream has none.  It returns a positive
value for wide, negative for byte, 0 for none.  Mixing the two kinds
of call on one stream is undefined.

The wide functions, `fgetwc`, `fputwc`, `fgetws`, `fputws`, `ungetwc` and
the formatted ones, convert between the stream's bytes and wide
characters by `LC_CTYPE`.  On input, bytes that are no character are
an encoding error: `fgetwc` sets `errno` to `EILSEQ` and returns
`WEOF`.  A sequence cut short by the end of the file is an encoding
error too.  The stream's error indicator is not set by an encoding
error, so `ferror` and `feof` tell it from a read error and from the
end of the file.  The next call reads on from the byte after the bad
one.

```{.c .run}
#include <errno.h>
#include <locale.h>
#include <stdio.h>
#include <wchar.h>

int main(void)
{
    FILE *f = fopen("wide.txt", "w");
    wint_t c;

    fputs("\xc3\xa9t\xff\xc3\xa9", f);    /* "ét", bad byte, "é" */
    fclose(f);
    setlocale(LC_CTYPE, "C.UTF-8");
    f = fopen("wide.txt", "r");
    printf("%d ", fwide(f, 0));
    while (errno = 0, (c = fgetwc(f)) != WEOF || !feof(f)) {
        if (c == WEOF)
            printf("[EILSEQ %d %d] ", errno == EILSEQ, ferror(f));
        else
            printf("%x ", (unsigned)c);
    }
    printf("%d\n", fwide(f, 0) > 0);
    fclose(f);
    remove("wide.txt");
    return 0;
}
```

```{.output}
0 e9 74 [EILSEQ 1 0] e9 1
```

## <wctype.h>

`<wctype.h>` classifies wide characters as `<ctype.h>` classifies
bytes:
- `iswalnum`, `iswalpha`, `iswblank`, `iswcntrl`, `iswdigit`,
  `iswgraph`, `iswlower`, `iswprint`, `iswpunct`, `iswspace`, `iswupper`
  and `iswxdigit` test for each class.
- `towupper` and `towlower` map between cases.
- `wctype("alpha")` and `iswctype(c, t)` test for a class named at run
  time; `wctrans("toupper")` and `towctrans(c, t)` map by a name in the
  same way.  An unknown name gives 0.

In `"C"` the classes are ASCII's, as `<ctype.h>` has them, and no wide
character past 0x7F is in any.  In the UTF-8 locales they are Unicode's,
from the Unicode Character Database 16.0, as glibc's C.UTF-8 draws
them:
- Letters are `alpha`, and those with case `upper` or `lower`.  So
  are the digits of other scripts.
- Symbols and punctuation are `punct`.
- `digit` and `xdigit` are ASCII's only, as C requires (7.30.2.1.5).

The case mappings are Unicode's simple ones, a character for a
character: `towupper(L'ß')` is `ß`, which has no one-character
capital.

```{.c .run}
#include <locale.h>
#include <stdio.h>
#include <wctype.h>

int main(void)
{
    const wchar_t s[] = L"Aé€٣ ß!";
    int i;

    for (i = 0; i < 2; i++) {
        const wchar_t *p;

        setlocale(LC_CTYPE, i ? "C.UTF-8" : "C");
        for (p = s; *p; p++)
            printf("%c%c%c%c ", iswalpha(*p) ? 'a' : '-',
                   iswupper(*p) ? 'u' : '-', iswpunct(*p) ? 'p' : '-',
                   iswdigit(*p) ? 'd' : '-');
        printf("\n");
    }
    printf("%x %x %x %x\n", (unsigned)towupper(L'é'),
           (unsigned)towlower(0x130), (unsigned)towupper(L'ß'),
           (unsigned)towctrans(L'z', wctrans("toupper")));
    printf("%d %d\n", iswctype(L'ж', wctype("lower")),
           (int)wctype("vowel"));
    return 0;
}
```

```{.output}
au-- ---- ---- ---- ---- ---- --p- 
au-- a--- --p- a--- ---- a--- --p- 
c9 69 df 5a
1 0
```

`٣`, the Arabic-Indic digit three, is not a `digit`, which is `0` to
`9` alone.  glibc's tables put the other digits with the letters, in
`alpha`, so that `iswalnum` still takes them.

## <uchar.h>

`char16_t` and `char32_t` are `uint_least16_t` and `uint_least32_t`,
the element types of `u""` and `U""` literals.  Four functions convert
between them and multibyte characters, by `LC_CTYPE`, with an
`mbstate_t` as the restartable functions have:
- `mbrtoc32` and `c32rtomb` convert a character to and from its code
  point.
- `mbrtoc16` and `c16rtomb` convert to and from UTF-16.  A character
  past U+FFFF is two code units.  `mbrtoc16` gives the second on its
  next call, returning `(size_t)-3` and using no bytes.  `c16rtomb`
  holds a high surrogate, writing nothing, until the low one comes.
  A surrogate out of its pair is an encoding error.

```{.c .run}
#include <locale.h>
#include <stdio.h>
#include <string.h>
#include <uchar.h>

int main(void)
{
    const char *s = "\xf0\x9f\x98\x80";        /* U+1F600 */
    char16_t c16;
    char32_t c32;
    char out[8];
    mbstate_t st;
    size_t n;

    setlocale(LC_CTYPE, "C.UTF-8");
    memset(&st, 0, sizeof st);
    n = mbrtoc16(&c16, s, 4, &st);
    printf("%d %x", (int)n, (unsigned)c16);
    n = mbrtoc16(&c16, s + 4, 0, &st);
    printf(" %d %x\n", (int)n, (unsigned)c16);
    n = c16rtomb(out, 0xd83d, &st);
    printf("%d", (int)n);
    n = c16rtomb(out, 0xde00, &st);
    printf(" %d %d\n", (int)n, memcmp(out, s, 4) == 0);
    n = mbrtoc32(&c32, s, 4, &st);
    printf("%d %x\n", (int)n, (unsigned)c32);
    printf("%d\n", (int)c16rtomb(out, 0xde00, &st));
    return 0;
}
```

```{.output}
4 d83d -3 de00
0 4 1
4 1f600
-1
```
