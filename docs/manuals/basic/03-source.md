# Source text

A program is a text file of lines.  This chapter says what may stand in
a line: statements, labels, comments, names, numbers and strings.

## Lines {#lines}

A line has one statement, or several with colons between them, or none.
Blanks and tabs separate words and are otherwise ignored, and capitals
and small letters are the same everywhere but in a string or a comment:

```{.basic .run}
x = 3: PRINT x: : Print X * 2
```

```{.output}
 3 
 6 
```

The colon is needed.  `s32bc` refuses two statements with nothing
between them, as QBasic does; the interpreter and `s32sbc` take them:

```{.basic .refuse expect="end-of-statement"}
x = 2 PRINT x
```

**A long statement** goes on in the next line when its line ends with an
underscore.  What follows the underscore in its line is a comment:

```{.basic .run}
total = 10 + 20 _   the first two
      + 30
PRINT total
```

```{.output}
 60 
```

An underscore in a comment, a string or a `DATA` statement continues
nothing.

A line may be of any length.  It ends with a line feed, a carriage
return, or both, so files from DOS are read as they are.  A Ctrl-Z
(character 26) ends the text, as it did there.

**Characters** outside ASCII may stand in strings and comments only.  A
string has the bytes of the file, so in a file in UTF-8 `"é"` is two
characters long.  A character that has no meaning where it stands, such
as `@`, is an error, found before the program runs.  `[` and `]` are
read as `(` and `)`, and `?` as `PRINT`.

## Comments {#comments}

An apostrophe begins a comment anywhere outside a string.  `REM` is a
statement, so another before it in its line needs a colon:

```{.basic .run}
REM the radius
r = 2           ' in metres
PRINT r: REM and no more
```

```{.output}
 2 
```

In `DATA` an apostrophe is part of the data, not a comment.

The two differ after `THEN`.  An apostrophe leaves the line ended
there, and a block follows, up to `END IF`.  `REM` is a statement, so
the `IF` is one of a single line, complete:

```{.basic .run}
IF 1 = 2 THEN REM nothing to do
PRINT "printed"
IF 1 = 2 THEN   ' nothing to do
    PRINT "not printed"
END IF
```

```{.output}
printed
```

A comment that begins with a `$` word is an instruction to the
compiler: `$INCLUDE` (chapter 2), and `$DYNAMIC` and `$STATIC` (chapter
8).  Any other is a comment like the rest.

## Labels and line numbers {#labels}

A statement that `GOTO`, `GOSUB`, `RESTORE`, `RESUME` or `ON` goes to is
marked by a label at the start of its line: a name with a colon, or a
number, with a colon or without:

```{.basic .run}
      GOTO 20
10    PRINT "ten": GOTO last
20    PRINT "twenty": GOTO 10
last: PRINT "the last"
```

```{.output}
twenty
ten
the last
```

A number is only a name for its line.  Lines run in the order of the
text, whatever their numbers, and most need none.  A number may have a
fraction, `10.5`, and may be as large as 2147483647.  A line may have a
number and then a name:

```{.basic .run}
10 again: n = n + 1
20 IF n < 3 THEN GOTO again
30 PRINT n
```

```{.output}
 3 
```

A label has a name's letters, digits and periods, and no type
character.  A variable may have the same name:

```{.basic .run}
count = 5
count: PRINT count
```

```{.output}
 5 
```

A name with a colon further along the line is not a label but the call
of a `SUB` without arguments:

```{.basic .run}
PRINT "a": rule: PRINT "b"
END

SUB rule
    PRINT "----"
END SUB
```

```{.output}
a
----
b
```

At the start of a line the same text is a label, and the `SUB` is not
called.  `CALL rule` is the way to call it there.

A label belongs to the main program or to the procedure it is in, and
`GOTO` cannot leave a procedure.  The same label twice is an error for
`s32bc`, even in two procedures:

```{.basic .refuse expect="label-twice"}
10 tidy
END
SUB tidy
10 PRINT "tidy"
END SUB
```

The interpreter and `s32sbc` let each procedure have labels of its own,
and where one procedure has a label twice, the first counts.

## Names {#names}

A name is a letter followed by letters, digits and periods.  QBasic
allows 40 characters, and `s32bc` holds a program to that; the others
take 63.

The last character of a name may say its type (chapter 4): `%` INTEGER,
`&` LONG, `!` SINGLE, `#` DOUBLE, `$` STRING.  It is part of the name,
so that these are five variables, and the name without one is the
SINGLE, unless a `DEF` statement has said otherwise:

```{.basic .run}
n% = 1: n& = 2: n! = 3: n# = 4: n$ = "five"
PRINT n%; n&; n!; n#; n$; n
```

```{.output}
 1  2  3  4 five 3 
```

An array may have the name of a variable and has nothing to do with it:

```{.basic .run}
DIM a(3)
a = 1
a(2) = 2
PRINT a; a(2)
```

```{.output}
 1  2 
```

A period is a character like another, `file.size`.  In the name of a
record's variable it also separates the field (chapter 8).

A name that begins with `FN` is a function's, made by `DEF FN` (chapter
7), and cannot be a variable's, a `SUB`'s or a `FUNCTION`'s.

The interpreter and `s32sbc` let an underscore stand in a name, which
QBasic does not, and `s32bc` refuses it:

```{.basic .any .run}
line_count = 12
PRINT line_count
```

```{.output}
 12 
```

## Words of the language {#words}

These cannot be names, alone or with one of `%`, `&`, `!` and `#`:

> `ABS` `ACCESS` `ALIAS` `AND` `ANY` `APPEND` `AS` `ASC` `ATN` `BASE`
> `BEEP` `BINARY` `BLOAD` `BSAVE` `BYVAL` `CALL` `CALLS` `CASE` `CDBL`
> `CDECL` `CHAIN` `CHDIR` `CINT` `CIRCLE` `CLEAR` `CLNG` `CLOSE` `CLS`
> `COLOR` `COM` `COMMON` `CONST` `COS` `CSNG` `CSRLIN` `CVD` `CVDMBF`
> `CVI` `CVL` `CVS` `CVSMBF` `DECLARE` `DEF` `DEFDBL` `DEFINT` `DEFLNG`
> `DEFSNG` `DEFSTR` `DIM` `DO` `DOUBLE` `DRAW` `ELSE` `ELSEIF` `END`
> `ENDIF` `EOF` `EQV` `ERASE` `ERL` `ERR` `ERROR` `EXIT` `EXP` `FIELD`
> `FILEATTR` `FILES` `FIX` `FOR` `FRE` `FREEFILE` `FUNCTION` `GET`
> `GOSUB` `GOTO` `IF` `IMP` `INP` `INSTR` `INT` `INTEGER` `IS` `KEY`
> `KILL` `LBOUND` `LEN` `LET` `LINE` `LIST` `LOC` `LOCAL` `LOCATE`
> `LOCK` `LOF` `LOG` `LONG` `LOOP` `LPOS` `LPRINT` `LSET` `MKDIR` `MOD`
> `NAME` `NEXT` `NOT` `OFF` `ON` `OPEN` `OPTION` `OR` `OUT` `OUTPUT`
> `PAINT` `PALETTE` `PCOPY` `PEEK` `PEN` `PLAY` `PMAP` `POINT` `POKE`
> `POS` `PRESET` `PRINT` `PSET` `PUT` `RANDOM` `RANDOMIZE` `READ`
> `REDIM` `REM` `RESET` `RESTORE` `RESUME` `RETURN` `RMDIR` `RND`
> `RSET` `RUN` `SADD` `SCREEN` `SEEK` `SEG` `SELECT` `SETMEM` `SGN`
> `SHARED` `SHELL` `SIGNAL` `SIN` `SINGLE` `SLEEP` `SOUND` `SPC` `SQR`
> `STATIC` `STEP` `STICK` `STOP` `STRIG` `SUB` `SWAP` `SYSTEM` `TAB`
> `TAN` `THEN` `TIMER` `TO` `TROFF` `TRON` `TYPE` `UBOUND` `UEVENT`
> `UNLOCK` `UNTIL` `USING` `VAL` `VARSEG` `VIEW` `WAIT` `WEND` `WHILE`
> `WIDTH` `WINDOW` `WRITE` `XOR`

With a `$` they are free: `print$` and `name$` are variables like any
other.  The functions that give strings are the other way about.  These
are kept with their `$`, and are free without it:

> `CHR$` `COMMAND$` `HEX$` `INKEY$` `LCASE$` `LEFT$` `LTRIM$` `MID$`
> `MKD$` `MKDMBF$` `MKI$` `MKL$` `MKS$` `MKSMBF$` `OCT$` `RIGHT$`
> `RTRIM$` `SPACE$` `STR$` `UCASE$` `DATE$` `TIME$`

So `left`, `date` and `str` are good names for numbers:

```{.basic .run}
left = 2: date = 14: key$ = "k"
PRINT left; date; key$
```

```{.output}
 2  14 k
```

`ENVIRON`, `ERDEV`, `INPUT`, `IOCTL`, `STRING` and `VARPTR` are kept
both ways.

Some of the words do nothing here that a program could use, and are kept
because QBasic keeps them.  The interpreter and `s32sbc` let most of
those be names.  `s32bc` refuses each:

```{.basic .refuse expect="name"}
base = 10
```

## Numbers {#numbers}

A number without a period or an exponent is a whole number, and its
size says its type:

| Written | Type |
|---|---|
| `0` to `32767` | INTEGER |
| `32768` to `2147483647` | LONG |
| larger | DOUBLE |

One with a period or an exponent is a SINGLE if it has at most 7 digits,
the exponent's not counted, and a DOUBLE if it has more.  Zeros in front
count, so `0.0000001` is a DOUBLE.  The exponent is written with `E`, or
with `D`, which makes a DOUBLE of any number:

```{.basic .run}
PRINT 1.5; .5; 5.; 1E3; 1.5E-2; 3.141592653589793
PRINT 1 / 3; 1D0 / 3
```

```{.output}
 1.5  .5  5  1000  .015  3.141592653589793 
 .3333333  .3333333333333333 
```

A type character after the number decides instead: `%`, `&`, `!` or `#`.
The first two are for whole numbers only, and `1.5%` is an error.

`&H` begins a number in hexadecimal.  `&O`, or `&` alone, begins one in
octal.  One of up to 16 bits is an INTEGER and one of up to 32 a LONG,
and in both the highest bit is the sign:

```{.basic .run}
PRINT &HFF; &O17; &17; &H7FFF; &H8000; &HFFFF
PRINT &HFFFF&; &H10000; &HFFFFFFFF
```

```{.output}
 255  15  15  32767 -32768 -1 
 65535  65536 -1 
```

With `&` after it a number of 16 bits is a LONG, and `&HFFFF&` is 65535.

A number that its type cannot hold is the error "Overflow", found
before the program runs:

```
Error in line 1: Overflow
```

That is so for `40000%`, `3000000000&`, `1E39`, `&H123456789`, and `&H`
with no digits.

A sign is not part of a number but an operator, and it has less
precedence than `^`: `-2 ^ 2` is -4.

SLOW BASIC has binary numbers too, `&B1010`.  QBasic has not, and
`s32bc` refuses them.

## Strings {#strings}

A string is written between double quotes, and has at most 255
characters.  At the end of a line the second quote may be left out.
There is no way to write a double quote inside: two together end one
string and begin another.  `CHR$(34)` is a double quote:

```{.basic .run}
PRINT "She said "; CHR$(34); "no"; CHR$(34); "."
PRINT "one""two"
PRINT "the quote may be missing
```

```{.output}
She said "no".
onetwo
the quote may be missing
```

A string that a program makes may have 32,767 characters.  Nothing in
a string written in the program stands for anything but itself: `\n` is
two characters, and a new line is `CHR$(13)`.
