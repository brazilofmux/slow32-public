# Settings

A setting is a switch or a value that changes how later commands work:
how many decimals a number shows, how a date is written, which
records are seen.  Each is given by a `SET` command and stays until
another changes it or the program ends.  The interpreter's settings
are dBASE III PLUS 1.1's, held to its own output (`test_dbase3_sets`
in `xbase/tests`, which runs `tests/dbase3/SETS.PRG` and compares what
it writes with what dBASE III wrote).  A compiled program takes the
same commands and has CA-Clipper 5.2's function `SET()` as well.  This
chapter lists the settings, says what each one changes, and says
where the two dialects differ.

## The SET command {#command}

```
SET word ON | OFF | (logical expression)
SET word [TO] value
```

The word may be cut to its first four letters, as every dBASE III
command word may be: `SET DELE ON` is `SET DELETED ON`, and `SET DECI
TO 4` is `SET DECIMALS TO 4`.  The same goes for `ON`, `OFF`, `TO` and
the names a setting takes (`SET DATE BRIT`).  A switch also takes a
logical expression in parentheses, as Clipper 5.2 does: `SET EXACT
(lFlag)` turns `EXACT` on when `lFlag` is true.

A setting the program does not have, or a switch with neither `ON` nor
`OFF` after it, is error 10, "Syntax error."  A value out of a
setting's range is error 46, "Illegal value."  A name a setting does
not take is error 36, "Unrecognized phrase/keyword in command."  These
are dBASE III's numbers in both programs, so `ON ERROR` sees them and
the setting stays as it was ([chapter 15](15-errors.md)):

```{.xbase .run}
ON ERROR ? "error", ERROR(), MESSAGE()
SET DECI TO 4
? 1/3
SET DECI TO 2
SET EXAC (.T.)
? "abc" = "ab"
SET TALK MAYBE
SET DECIMALS
SET FOO ON
SET MEMOWIDTH TO 3
SET DATE TO XYZ
```

```{.output .interp}
 0.3333
.F.
error         10 Syntax error.
error         10 Syntax error.
error         10 Syntax error.
error         46 Illegal value.
error         36 Unrecognized phrase/keyword in command.
```

```{.output .compiled}
         0.3333
.F.
error         10 Syntax error.
error         10 Syntax error.
error         10 Syntax error.
error         46 Illegal value.
error         36 Unrecognized phrase/keyword in command.
```

`SET` alone, typed at the interpreter's dot prompt, lists the
settings and their values.  dBASE III opens a full-screen menu of
them instead.

## The switches {#switches}

Each of these is `ON` or `OFF`.  The table gives the value each one
starts with and where it is described.

| Setting | Starts | What it does |
|---------|--------|--------------|
| `ALTERNATE` | `OFF` | The console's lines go to the file `SET ALTERNATE TO` opened as well ([chapter 14](14-reports.md)) |
| `BELL` | `ON` | The terminal's bell rings ([chapter 13](13-screen.md)) |
| `CARRY` | `OFF` | A new record starts as a copy of the one before it ([below](#carry)) |
| `CENTURY` | `OFF` | Dates show the year in four digits ([below](#dates)) |
| `CONFIRM` | `OFF` | A full field waits for Enter before going on to the next one ([chapter 13](13-screen.md)) |
| `CONSOLE` | `ON` | The console's lines go to the screen ([chapter 13](13-screen.md)) |
| `DELETED` | `OFF` | Deleted records are passed over ([chapter 9](09-records.md)) |
| `DELIMITERS` | `OFF` | A field being edited is shown between delimiters ([chapter 13](13-screen.md)) |
| `ESCAPE` | `ON` | Esc stops a program ([chapter 13](13-screen.md)) |
| `EXACT` | `OFF` | Strings compare equal only when the whole of both match ([chapter 5](05-expressions.md)) |
| `FIELDS` | `OFF` | Only the fields of `SET FIELDS TO` are seen (the interpreter; [below](#fields)) |
| `FIXED` | `OFF` | Numbers show `SET DECIMALS`' places ([below](#numbers)) |
| `HEADING` | `ON` (interpreter), `OFF` (compiled) | `LIST` and `DISPLAY` head their columns ([chapter 9](09-records.md)) |
| `MENU` | `ON` | `EDIT`, `APPEND` and `BROWSE` show their box of keys ([chapter 13](13-screen.md)) |
| `PRINT` | `OFF` | The console's lines go to the printer ([chapter 14](14-reports.md)) |
| `SAFETY` | `ON` | The interpreter asks before a command writes over a file ([chapter 14](14-reports.md)) |
| `SCOREBOARD` | `ON` | `READ` shows its messages on row 0 ([chapter 13](13-screen.md)) |
| `SOFTSEEK` | `OFF` | A `SEEK` that fails stops at the next key ([chapter 10](10-indexes.md)) |
| `STATUS` | `OFF` | The full-screen commands show dBASE III's status bar ([chapter 13](13-screen.md)) |
| `TALK` | `ON` | The interpreter reports what commands did ([chapter 2](02-using.md)) |
| `UNIQUE` | `OFF` | A new index keeps one record for each key ([chapter 10](10-indexes.md)) |
| `WRAP` | `OFF` | A menu's arrows go round from the last prompt to the first ([chapter 13](13-screen.md)) |

`SET MENUS` is dBASE III's spelling of `SET MENU`, and `SET NEAR` is
FoxPro's spelling of `SET SOFTSEEK`.  Clipper has no `SET TALK`, so a
compiled program never reports what commands did, whatever `TALK` is.

These switches are accepted and change nothing here: `SET DEBUG`,
`SET STEP`, `SET DOHISTORY`, `SET HISTORY` (which also takes `TO n`)
and `SET TITLE`, which are dBASE III's debugging and history; `SET
INTENSITY` and `SET HELP`; and `SET EXCLUSIVE`, since there is only
one user.  dBASE III's `SET CATALOG` and `SET VIEW` are not here, and
are error 10.

## Numbers {#numbers}

`SET DECIMALS TO n` is how many decimals the result of a division, a
square root, a logarithm or an exponential shows.  It starts at 2.
The interpreter takes 0 to 15, as dBASE III does; a compiled program
takes up to 18.  A number written in the program, or worked out from
other numbers by adding or multiplying them, keeps the decimals it
has ([chapter 5](05-expressions.md#numbers)).  `SET FIXED ON` shows
every number with `SET DECIMALS`' places:

```{.xbase .run}
? 1/3, 2, 1.5 * 2, SQRT(2), 10/4
SET FIXED ON
? 1/3, 2, 1.5 * 2, SQRT(2), 10/4
SET DECIMALS TO 0
? 1/3, 2, 1.5 * 2, SQRT(2), 10/4
```

```{.output .interp}
 0.33 2   3.0 1.41   2.50
 0.33 2.00   3.00 1.41   2.50
 0 2   3 1   2
```

```{.output .compiled}
         0.33          2          3.0          1.41          2.50
         0.33          2.00          3.00          1.41          2.50
         0          2          3          1          2
```

The widths are each dialect's: the interpreter's numbers are as wide
as dBASE III makes them, and a compiled program's are ten places
before the point, as Clipper's are.

## Dates {#dates}

`SET DATE name` sets how dates are written and read, by `?`, `DTOC()`
and `CTOD()`, and in a `GET`:

| Name | Written |
|------|---------|
| `AMERICAN` | `03/14/87` (the start) |
| `ANSI` | `87.03.14` |
| `BRITISH`, `FRENCH` | `14/03/87` |
| `GERMAN` | `14.03.87` |
| `ITALIAN` | `14-03-87` |
| `JAPAN` | `87/03/14` |
| `USA` | `03-14-87` |

`SET CENTURY ON` writes the year in four digits.  `SET DATE FORMAT
[TO] "picture"`, Clipper 5.2's, writes dates as the picture says: `dd`
is the day, `mm` the month, and `yy` or `yyyy` the year; any other
character is written as it is.  A picture with `yyyy` turns `CENTURY`
on, and `SET CENTURY` changes the year's width afterwards.  `CTOD()`
reads a date in the same order, whatever is between its numbers.

```{.xbase .run}
d = CTOD("03/14/87")
? d
SET DATE BRITISH
? d, CTOD("01/02/03")
SET DATE GERMAN
SET CENTURY ON
? d
SET DATE ANSI
? d
SET DATE FORMAT TO "yyyy-mm-dd"
? d, CTOD("1999-12-31")
SET CENTURY OFF
? d
SET DATE USA
? d
SET DATE AMERICAN
? d
```

```{.output}
03/14/87
14/03/87 01/02/03
14.03.1987
1987.03.14
1987-03-14 1999-12-31
87-03-14
03-14-87
03/14/87
```

dBASE III takes only `AMERICAN`, `ANSI`, `BRITISH`, `FRENCH`, `GERMAN`
and `ITALIAN`, without `TO`; `JAPAN`, `USA` and `SET DATE TO name` are
Clipper's, and the interpreter takes them too.  `SET EPOCH TO year`
(Clipper's) is the first year of the hundred that a two-digit year is
read in: under `SET EPOCH TO 1950`, `CTOD("01/01/49")` is in 2049.  It
starts at 0, which keeps the rule of [chapter 4](04-data.md): a year
below 50 is in the 2000s.  `SET MARK TO "c"` (dBASE IV's and
FoxPro's) writes dates with `c` between their numbers.

## Other values {#values}

| Setting | Starts | What it does |
|---------|--------|--------------|
| `SET MARGIN TO n` | 0 | The printer's left margin, 0 to 254 ([chapter 14](14-reports.md)) |
| `SET MEMOWIDTH TO n` | 50 | The width `LIST` and `?` show a memo field in; 8 at least |
| `SET TYPEAHEAD TO n` | 50 | The keys that may be typed ahead, 0 to 32,000; the buffer holds 4,096 here, whatever this says |
| `SET MESSAGE TO "text"` | none | The line `@ ... PROMPT` and `MENU TO` show their messages under ([chapter 13](13-screen.md)) |
| `SET MESSAGE TO row` | none | The row `@ ... PROMPT`'s messages are shown on (Clipper's) |
| `SET DEVICE TO SCREEN \| PRINT` | `SCREEN` | Where `@ ... SAY` writes ([chapter 14](14-reports.md)) |
| `SET DELIMITERS TO "cc" \| DEFAULT` | `::` | The characters either side of a field under `SET DELIMITERS ON` |
| `SET PATH TO dirs` | none | The directories, separated by `;` or `,`, where a file is looked for when it is not in the current one |
| `SET CODEPAGE TO "name"` | `"CP437"` | How text is read and written: `"CP437"` or `"UTF8"` ([chapter 4](04-data.md)) |
| `SET FUNCTION n TO "text"` | none | The function key Fn types the text ([below](#function)) |

`SET MARGIN` takes any number, as dBASE III does, and keeps it within
0 and 254.  `SET DEFAULT TO`, dBASE III's drive, is accepted and
changes nothing, since there are no drives.  A `MEMOWIDTH` under 8, a `TYPEAHEAD` over 32,000, or a
`MESSAGE` row past the screen's last row is error 46.  `SET MESSAGE
TO` with a number is error 45, "Not a Character expression.", in
dBASE III; the interpreter takes it as the row, as Clipper does.

The settings commands of the other chapters are `SET INDEX TO` and
`SET ORDER TO` ([chapter 10](10-indexes.md)); `SET FILTER TO` ([chapter 9](09-records.md)); `SET RELATION TO`
([below](#relation)); `SET ALTERNATE TO` and
`SET PRINTER TO` ([chapter 14](14-reports.md)); `SET FORMAT TO`, `SET
KEY`, and `SET COLOR TO` ([chapter 13](13-screen.md)); and `SET
PROCEDURE TO` ([chapter 7](07-procedures.md)).

## Function keys {#function}

```
SET FUNCTION n TO "text"
SET FUNCTION "Fn" TO "text"
```

After `SET FUNCTION`, the function key Fn (n from 1 to 10) types the
text wherever the program reads keys: in `ACCEPT`, `INPUT` and `WAIT`,
in a `GET`, in `BROWSE` and the other full-screen commands, and to
`INKEY()`.  A `;` in the text is Enter, so that `SET FUNCTION 3 TO
"Smith;"` makes F3 answer a question with Smith.  The dot prompt is not
one of these places: it reads a line as the terminal gives it, so the
keys there are dBASE III's only in a program.  An `n`
outside 1 to 10 is error 104, "Unknown function key."  `SET FUNCTION n
TO ""` gives the key back to the program, which sees its own code
(`INKEY()` gives -1 for F2; F1 is 28).  The interpreter's screen tests
(`FKEYS` in `xbase/tests/screen`) type F2 into `ACCEPT` and F3 into a
`GET`.

## SET CARRY {#carry}

With `SET CARRY ON`, a new record that `APPEND` or `INSERT` makes on
the screen starts as a copy of another: `APPEND`'s as the table's last
record, `INSERT`'s as the current record.  Every field is copied
but the memo fields.  The record is kept even if nothing in it is
changed, since it is no longer blank.  `BROWSE`'s new records are
copied too, but `BROWSE` takes one back if it is left as it came, as
it takes back a blank one.  `BROWSE`'s question "Add new records?
(Y/N)" writes its answer, `Yes` or `No`, to the alternate file, as
dBASE III's does.  `APPEND BLANK` and `INSERT BLANK` make
blank records whatever `CARRY` is.  This is all as dBASE III does it
(the screen tests `CARRY` and `BRWCARRY`).

## SET FIELDS {#fields}

```
SET FIELDS TO [field | alias->field | ALL, ...]
SET FIELDS ON | OFF
CLEAR FIELDS
```

`SET FIELDS TO` is dBASE III PLUS's view of a table: it names the
fields to be seen, and hides the rest.  Each `SET FIELDS TO` adds its
fields to the list and turns `FIELDS` on.  `ALL` adds every field of
the current table; `alias->field` adds a field of another work area's.
The list keeps the table's own order of fields, whatever order they
were named in.  A field no open table has is error 12, "Variable not
found.", and the fields before it in the command are added.  `SET
FIELDS TO` with nothing after it empties the list but leaves `FIELDS`
on, so that no field is seen.  `CLEAR FIELDS` empties the list and
turns `FIELDS` off, and so does `CLEAR ALL`.  Opening a table turns
`FIELDS` off, and opening or closing a table takes its fields out of
the list.

While `FIELDS` is on, a field not in the list is not a field to an
expression, so it is error 12, or a memory variable of the same name
if there is one.  `LIST` and `DISPLAY` with no list of their own show
the listed fields, and then the listed fields of the work areas that
`SET RELATION` reaches from this one.  `COPY TO` (also with `SDF` and
`DELIMITED`), `COPY STRUCTURE`, `TOTAL` and `APPEND FROM` take only the
listed fields; `EDIT`, `APPEND`, `INSERT` and `BROWSE` show only
those.  `REPLACE` of a hidden field, and a hidden field named in a
`FIELDS` clause, are error 12.  `DISPLAY STRUCTURE` marks the listed
fields with `>`.  Some things see every field, since they belong to
the table rather than to the program: an index's key, `SET FILTER`,
`SET RELATION`, `LOCATE` and `CONTINUE`, and `SORT`.

The example uses the table `staff` of [chapter 9](09-records.md),
made by this program:

```{.file name="mkstaff.prg"}
SET SAFETY OFF
DBCREATE("staff", {{"NAME", "C", 10, 0}, {"DEPT", "C", 5, 0}, ;
   {"SALARY", "N", 8, 2}, {"AGE", "N", 3, 0}})
USE staff
APPEND BLANK
REPLACE name WITH "Ada", dept WITH "SALES", salary WITH 1200.5, ;
   age WITH 36
APPEND BLANK
REPLACE name WITH "Brian", dept WITH "ADMIN", salary WITH 900, ;
   age WITH 7
APPEND BLANK
REPLACE name WITH "Cy", dept WITH "SALES", salary WITH 1500, age WITH 52
APPEND BLANK
REPLACE name WITH "Dot", dept WITH "ADMIN", salary WITH 1100.25, ;
   age WITH 41
APPEND BLANK
REPLACE name WITH "Eve", dept WITH "DEV", salary WITH 2000, age WITH 29
APPEND BLANK
REPLACE name WITH "Fay", dept WITH "DEV", salary WITH 1750.75, ;
   age WITH 33
APPEND BLANK
REPLACE name WITH "Gus", dept WITH "SALES", salary WITH 980, age WITH 45
APPEND BLANK
REPLACE name WITH "Hal", dept WITH "DEV", salary WITH 2100, age WITH 61
GO TOP
```

```{.xbase .run .interp}
DO mkstaff
ON ERROR ? "error", ERROR(), MESSAGE()
SET FIELDS TO age, name
LIST NEXT 2
? dept
SET FIELDS TO salary
DISPLAY
LOCATE FOR dept = "DEV"
? RECNO(), name
SET FIELDS OFF
? dept
CLEAR FIELDS
```

```{.output}
Record#  NAME       AGE
      1  Ada         36
      2  Brian        7

error         12 Variable not found.
Record#  NAME         SALARY AGE
      2  Brian        900.00   7

         5 Eve       
DEV  
```

Clipper has no `SET FIELDS`: its guide gives the job to its DBU
utility.  In a compiled program `SET FIELDS` and `CLEAR FIELDS` are
error 10.

## SET RELATION {#relation}

```
SET RELATION TO expression INTO alias
SET RELATION TO [TO] expression INTO alias, ... [ADDITIVE]
SET RELATION TO
```

`SET RELATION` links the current work area to another: each time the
current table moves to a record, the other table moves to the record
that goes with it.  With an index open in the other area, that is the
record `SEEK expression` finds; with none, the expression is a record
number, and the other table goes to that record.  When there is no
such record, the other table is at its end, where its fields are
blank: Brian and Eve, under 30, have no record in `pay`, and a number
from a blank record is 0.  Every command that moves the current table moves the other one
with it: `SKIP` and `GO`, and also `LIST`, `REPLACE`, `COUNT`, `SUM`,
`REPORT FORM` and every other command that walks through the records.
`SET RELATION TO` alone ends the link.  An expression that is not a
number, into a table with no index open, is error 26, "Database is not
indexed.", in the interpreter, as in dBASE III.

The other table may have a relation of its own, and moving this one
moves the whole chain: each table in it goes to its record before the
next is looked up.  Under the interpreter a work area has one relation,
as in dBASE III, and a second in the same command is dBASE III's error
10, "Syntax error.", with nothing changed.  A compiled program has
Clipper's second form: up to eight relations from one area, in a list
(`TO` before each after the first is allowed), `INTO` naming the area
by an expression in parentheses if it likes, and `ADDITIVE` keeping
those already set rather than replacing them; a ninth is DBFNTX/1027,
"Limit exceeded".  `DBSETRELATION()` adds one in the same way, and
`DBRELATION(n)` and `DBRSELECT(n)` give the `n`th one's expression and
its area.

```{.xbase .run .interp}
DO mkstaff
COPY TO pay FIELDS name, salary FOR age > 30
SELECT 2
USE pay
INDEX ON name TO payname
SELECT 1
SET RELATION TO name INTO pay
LIST name, age, pay->salary
```

```{.output}
Record#  name       age pay->salary
      1  Ada         36     1200.50
      2  Brian        7        0.00
      3  Cy          52     1500.00
      4  Dot         41     1100.25
      5  Eve         29        0.00
      6  Fay         33     1750.75
      7  Gus         45      980.00
      8  Hal         61     2100.00
```

## SET() {#set-function}

```
SET(n [, value])
```

`SET()` is Clipper's function for the settings: it returns setting
`n`'s value, and with a second argument gives the setting that value.
It returns the value from before the change, so that a program can
put it back.  In a compiled program `set.ch`'s names stand for the
numbers (`_SET_EXACT` is 1); the interpreter has no preprocessor, so
it takes the numbers.

```{.xbase .run .compiled}
LOCAL cOld
? SET(_SET_DECIMALS), SET(_SET_EXACT)
SET(_SET_DECIMALS, 4)
? 1/3
cOld := SET(_SET_DATEFORMAT, "dd.mm.yyyy")
? cOld, SET(_SET_DATEFORMAT), CTOD("14.03.1987")
SET(_SET_DATEFORMAT, cOld)
? CTOD("03/14/87")
```

```{.output}
         2 .F.
         0.3333
mm/dd/yy dd.mm.yyyy 14.03.1987
03/14/87
```

The numbers are Clipper 5.2's, 1 to 38, each named `_SET_` and the
setting: `EXACT` (1), `FIXED` (2), `DECIMALS` (3), `DATEFORMAT` (4),
`EPOCH` (5), `PATH` (6), `DEFAULT` (7), `EXCLUSIVE` (8), `SOFTSEEK`
(9), `UNIQUE` (10), `DELETED` (11), `CANCEL` (12), `DEBUG` (13),
`TYPEAHEAD` (14), `COLOR` (15), `CURSOR` (16), `CONSOLE` (17),
`ALTERNATE` (18), `ALTFILE` (19), `DEVICE` (20), `EXTRA` (21),
`EXTRAFILE` (22), `PRINTER` (23), `PRINTFILE` (24), `MARGIN` (25),
`BELL` (26), `CONFIRM` (27), `ESCAPE` (28), `INSERT` (29), `EXIT`
(30), `INTENSITY` (31), `SCOREBOARD` (32), `DELIMITERS` (33),
`DELIMCHARS` (34), `WRAP` (35), `MESSAGE` (36), `MCENTER` (37) and
`SCROLLBREAK` (38).
`_SET_DATEFORMAT` gives the format as a picture (`"mm/dd/yy"`), and
takes any picture, as `SET DATE FORMAT` does.  100 is `SET CODEPAGE`'s
name, which is this program's own.  Settings this program does not act
on (`_SET_EXTRA`, `_SET_MCENTER` and the like) keep the value they are
given, so that a program reads back what it set.

## Where the interpreter differs from dBASE III {#differences}

The interpreter takes some things dBASE III refuses: `SET DATE TO
name`, `JAPAN` and `USA`; `SET DATE FORMAT`; `SET MESSAGE TO` a row;
and a switch's logical expression in parentheses.  `SET MARGIN` keeps
a number past 254 at 254.  `SET` alone lists the settings rather than
opening dBASE III's menu.  dBASE III finds a name that names nothing
before a command starts; the interpreter finds it when it first
evaluates the expression.  The record pointer is left where it was
either way, but `LIST` has written its heading by then, which dBASE
III has not.
