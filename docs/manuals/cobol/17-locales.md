# Locales

A *locale* is the conventions of a language and a place: the order
in which its alphabet sorts, and how it writes a date and a time.
COBOL 2002 added locales to the language, for the functions that use
them.  Everything else in a program is unchanged by a locale: a
relation condition still compares by the program's collating
sequence, which is the order of the bytes unless the program names
an alphabet (chapter 3), and a `MOVE` or `DISPLAY` writes what it
always writes.

## Naming a locale

```
SPECIAL-NAMES.
    LOCALE locale-name IS {"external-name" | external-name}
```

The external name is a locale's usual name, in any of the spellings
in use: `"sv_SE.UTF-8"`, `"sv-SE"` and `"sv"` are the same locale.
The locales available are those whose collation SLOW-32 carries,
taken from CLDR 46, the Unicode Consortium's locale data:

> az be bg br bs ca cs cy da de de_AT de_CH dsb el en eo es et fi fo fr
> fr_CA fy ga gl hr hsb hu is it kl lb lt lv mk mt nb nl nn no pl pt
> ro ru se sk sl smn sq sr sr_Latn sv tr uk

and `POSIX` (or `C`), the standard's own locale, which sorts by the
Unicode collation's default order and writes dates `MM/DD/YY`.  A
country after the language (`en_US`, `es_MX`) is taken, and
the language's locale used.  A name not among these is an error at
compile time.

## The functions

| Function | Value |
|---|---|
| `LOCALE-COMPARE(a b [locale-name])` | `<`, `=` or `>`: how `a` and `b` sort in the locale |
| `LOCALE-DATE(date [locale-name])` | a date `YYYYMMDD` as the locale writes it |
| `LOCALE-TIME(time [locale-name])` | a time `HHMMSS` as the locale writes it |
| `LOCALE-TIME-FROM-SECONDS(s [locale-name])` | (2014) a time given as seconds past midnight |
| `STANDARD-COMPARE(a b [order-name [level]])` | `<`, `=` or `>` by ISO 14651's default order |

Without a locale-name, each uses the program's current locale, below.
The arguments may be alphanumeric, holding UTF-8, or national.  A
comparison ignores trailing spaces, so items of different lengths
compare by their text.

```{.cobol .run opts="-std=2014"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. NAMES.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           LOCALE SWEDISH IS "sv_SE.UTF-8"
           LOCALE GERMAN IS "de_DE".
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  NAME-1              PIC X(10) VALUE "Öster".
       01  NAME-2              PIC X(10) VALUE "Zeta".
       PROCEDURE DIVISION.
           IF NAME-1 < NAME-2
               DISPLAY 'BYTES:   Öster < Zeta'
           ELSE
               DISPLAY 'BYTES:   Öster > Zeta'
           END-IF.
           DISPLAY 'GERMAN:  Öster ' FUNCTION LOCALE-COMPARE(
               NAME-1 NAME-2 GERMAN) ' Zeta'.
           DISPLAY 'SWEDISH: Öster ' FUNCTION LOCALE-COMPARE(
               NAME-1 NAME-2 SWEDISH) ' Zeta'.
           DISPLAY 'SV ' FUNCTION LOCALE-DATE("20261214" SWEDISH)
               ' ' FUNCTION LOCALE-TIME("153005" SWEDISH).
           DISPLAY 'DE ' FUNCTION LOCALE-DATE("20261214" GERMAN)
               ' ' FUNCTION LOCALE-TIME-FROM-SECONDS(55805 GERMAN).
           STOP RUN.
```

```{.output}
BYTES:   Öster > Zeta
GERMAN:  Öster < Zeta
SWEDISH: Öster > Zeta
SV 14 dec. 2026 15:30:05
DE 14.12.2026 15:30:05
```

In UTF-8 an `Ö` is the bytes X"C396", which come after a `Z`, so the
relation condition finds `Öster` greater.  German sorts `Ö` with `O`;
Swedish puts it at the end of the alphabet, after `Z`, `Å` and `Ä`.

Dates and times are written as CLDR's *medium* formats for the
locale, the same that ICU and so most applications use.  In English
the time has AM or PM, after a narrow no-break space (U+202F), as
CLDR 46 has it.  A date or time that is not a real one raises
`EC-ARGUMENT-FUNCTION` (chapter 15).

`STANDARD-COMPARE` uses the default order of the Unicode Collation
Algorithm, which ISO 14651 names `ISO_14651_2020_TABLE1`, with no
locale's changes to it.  Named in SPECIAL-NAMES by `ORDER TABLE
order-name IS "ISO_14651_2020_TABLE1"` (the only table there is), it
can be given a *level*: 1 compares letters alone, 2 accents as well,
3 case as well, and 4, or none, everything.

## The current locale

A program starts in the *user default* locale, which is the run's
environment, as on Unix: the variable `LC_ALL`, if it is set; else
`LC_COLLATE` for the collation, or `LC_TIME` for dates and times;
else `LANG`.  If none is set, the run is in `POSIX`; if the one that applies names
a locale not available, the run is in `POSIX` too.  A function
using that category then raises `EC-LOCALE-MISSING`, if it is checked
(chapter 15); the condition is fatal, and unchecked the function
answers as `POSIX` would.  The *system default* is `POSIX`.

`SET` changes the current locale, all of it or one category of it,
and saves and restores it:

```
SET LOCALE {LC_ALL | LC_COLLATE | LC_CTYPE | LC_MESSAGES |
            LC_MONETARY | LC_NUMERIC | LC_TIME} ...
    TO {locale-name | USER-DEFAULT | SYSTEM-DEFAULT | pointer}
SET pointer TO LOCALE LC_ALL
```

```{.cobol .run opts="-std=2002" env="LC_ALL=de_DE.UTF-8"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SWITCH.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           LOCALE CZECH IS "cs_CZ"
           ORDER TABLE DUCET IS "ISO_14651_2020_TABLE1".
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  SAVED               USAGE POINTER.
       PROCEDURE DIVISION.
           DISPLAY 'START ' FUNCTION LOCALE-COMPARE("ch" "h")
               ' ' FUNCTION LOCALE-DATE("20261214").
           SET SAVED TO LOCALE LC_ALL.
           SET LOCALE LC_ALL TO CZECH.
           DISPLAY 'CZECH ' FUNCTION LOCALE-COMPARE("ch" "h")
               ' ' FUNCTION LOCALE-DATE("20261214").
           SET LOCALE LC_COLLATE TO SYSTEM-DEFAULT.
           DISPLAY 'MIXED ' FUNCTION LOCALE-COMPARE("ch" "h")
               ' ' FUNCTION LOCALE-DATE("20261214").
           SET LOCALE LC_ALL TO SAVED.
           DISPLAY 'BACK  ' FUNCTION LOCALE-COMPARE("ch" "h")
               ' ' FUNCTION LOCALE-DATE("20261214").
           DISPLAY 'a/á ' FUNCTION STANDARD-COMPARE("a" "á")
               ' level 1 ' FUNCTION STANDARD-COMPARE("a" "á" DUCET 1).
           DISPLAY 'A/a ' FUNCTION STANDARD-COMPARE("A" "a")
               ' level 2 ' FUNCTION STANDARD-COMPARE("A" "a" DUCET 2).
           STOP RUN.
```

```{.output}
START < 14.12.2026
CZECH > 14. 12. 2026
MIXED < 14. 12. 2026
BACK  < 14.12.2026
a/á < level 1 =
A/a > level 2 =
```

The run's environment set `LC_ALL` to German.  Czech sorts `ch` as a
letter of its own, after `h`.  Setting `LC_COLLATE` alone back to the
system default left Czech dates.  A change made in a called program
stays when it returns.  Only the collation and the dates and times
have any effect; the other categories can be set and saved, and do
nothing.

## Not provided

COBOL 2002's other uses of a locale are refused by the compiler with
a message saying so: an alphabet that is a locale's order (`ALPHABET
name IS LOCALE`), which would make relation conditions, `SORT` and
`MERGE` sort by it; the `LOCALE` phrase of `UPPER-CASE`, `LOWER-CASE`,
`NUMVAL-C` and `TEST-NUMVAL-C`; `CHARACTER CLASSIFICATION`; and the
`LOCALE` phrase of a PICTURE, for a locale's currency.  A sort in a
locale's order can be had with a table sort or an input procedure
that compares by `LOCALE-COMPARE`.
