# Tables

The data an xBase program keeps is in tables: files in dBASE III's
`.DBF` format, each a list of records made of the same fields.  This
chapter covers what a table is, its fields and their types, the record
pointer and the commands that move it, how records are added, changed
and deleted, the work areas tables are open in, memo fields, and the
commands that make one table's structure from another's.  Finding
records, scopes and conditions are chapter 9's; indexes, chapter 10's;
copying records between tables and text files, chapter 11's.

## Tables and their files {#dbf}

A table is a `.DBF` file: a header that names its fields, then its
records, each as wide as its fields together and one byte more, the
mark that says whether it is deleted.  The files are dBASE III PLUS's,
byte for byte, and dBASE III, FoxPro and Clipper read the files these
programs write, and the other way about.  A table with memo fields
keeps their text in a second file, of the same name with `.DBT` after
it.

`USE name` opens a table, `.dbf` after the name unless it has an
extension, and `USE` alone closes it.  `DBCREATE(file, structure)`
makes one from an array that gives each field as `{name, type, width,
decimals}`.  It is Clipper's, and the interpreter has it too; dBASE
III makes tables with the `CREATE` dialogue, or from another table
(`CREATE FROM`, [below](#structures)).  `DBF()` is the table open:
the name as it was typed under the interpreter, as dBASE III gives it,
and the alias in a compiled program, as Clipper's guide has it.

```{.xbase .run}
DBCREATE("people", {{"NAME", "C", 12, 0}, {"AGE", "N", 3, 0}, ;
   {"PAID", "N", 8, 2}, {"BORN", "D", 8, 0}, {"MEMBER", "L", 1, 0}})
USE People
? DBF(), RECCOUNT(), FIELD(2)
USE
```

```{.output .interp}
People.dbf          0 AGE
```

```{.output .compiled}
PEOPLE          0 AGE
```

`DISPLAY STRUCTURE` and `LIST STRUCTURE` show a table's fields, under
the interpreter as dBASE III shows them.  The date of the last update
is the header's bytes 1 to 3, the year (in two digits, as dBASE III
keeps it), month and day; a table written today has today's.  This
example writes a date of its own there with the low-level file
functions (chapter 11), so that it shows the same date every day:

```{.xbase .run .interp}
DBCREATE("people", {{"NAME", "C", 12, 0}, {"AGE", "N", 3, 0}, ;
   {"PAID", "N", 8, 2}, {"BORN", "D", 8, 0}, {"MEMBER", "L", 1, 0}})
h = FOPEN("people.dbf", 2)
FSEEK(h, 1)
FWRITE(h, CHR(87) + CHR(3) + CHR(14))
FCLOSE(h)
USE people
LIST STRUCTURE
? LUPDATE()
```

```{.output}
Structure for database: people.dbf
Number of data records:       0
Date of last update   : 03/14/87
Field  Field Name  Type       Width    Dec
    1  NAME        Character     12
    2  AGE         Numeric        3
    3  PAID        Numeric        8      2
    4  BORN        Date           8
    5  MEMBER      Logical        1
** Total **                      33

03/14/87
```

## Fields {#fields}

A field has a name, a type and a width; a number has a count of
decimals as well.  A name is a letter, then letters, digits and `_`,
ten at most; a longer one is cut to ten.  The types are dBASE III's
five:

| Type | | Width | What it holds |
|------|-------------|------------|--------------------------------------|
| `C` | character | 1 to 254 | text, padded with blanks |
| `N` | numeric | 1 to 19 | a number as text, right-aligned, with its decimals |
| `D` | date | 8 | `YYYYMMDD` |
| `L` | logical | 1 | `T` or `F` |
| `M` | memo | 10 | the number of the memo's first block in the `.DBT` |

A table has 128 fields at most, and a record 4,000 bytes, dBASE III's
limits: a structure past either is not made (the create error,
`DBFNTX/1004`, compiled).  Clipper's tables may have character fields
wider than 254, the high byte of the width kept where the decimals
go, and both programs read and write them whole.

A field is read by its name, and gives a value of its type: a
character field all of its width, blanks and all; a number at the
field's own width and decimals.  A blank number is 0, a blank date the
empty date, and a blank logical false.  When a field and a memory
variable have one name, the name is the field; `M->name` is the
variable, and `alias->name` a field of the table open
[in another area](#areas).

## Records and the record pointer {#records}

One record of an open table is the current one, the one its field
names read.  `RECNO()` is its number, from 1; `RECCOUNT()` (and
Clipper's `LASTREC()`) how many records there are.  The pointer moves
with these:

| Command | Goes to |
|------------------|----------------------------------------------------|
| `GO TOP` | the first record (in index order, with an index) |
| `GO BOTTOM` | the last |
| `GO n`, `GOTO n` | record `n` |
| `SKIP [n]` | `n` records on, 1 if not given; back if `n` is negative |

Past the last record is the end of the table: `EOF()` is true, and the
record is one past the last, all its fields blank.  Before the first,
`BOF()` is true and the record is the first.  Going there is not an
error, but going further is, under the interpreter: `SKIP` at the end
is "End of file encountered", and `SKIP -1` at the beginning
"Beginning of file encountered", as in dBASE III, the pointer left
where it was.  Compiled, as in Clipper, neither is an error, and the
pointer stays at the end, or at the first record.  An empty table is
at its end and its beginning at once.

```{.xbase .run}
DBCREATE("people", {{"NAME", "C", 12, 0}, {"AGE", "N", 3, 0}})
USE people
APPEND BLANK
REPLACE name WITH "Ada", age WITH 36
APPEND BLANK
REPLACE name WITH "Brian", age WITH 7
GO BOTTOM
? RECNO(), name
SKIP
? RECNO(), EOF(), "[" + name + "]", age
GO TOP
SKIP -1
? RECNO(), BOF(), name
```

```{.output}
         2 Brian       
         3 .T. [            ]   0
         1 .T. Ada         
```

`GO` to a record that is not there is where the dialects part.  dBASE
III calls it an error, "Record is out of range.", and then goes to the end
of the table (for a number too large) or to the first record with
`BOF()` true (for one below 1).  Clipper goes to the end with `EOF()`
and `BOF()` both true, and says nothing:

```{.xbase .run}
DBCREATE("people", {{"NAME", "C", 12, 0}})
USE people
APPEND BLANK
GO 9
? RECNO(), EOF(), BOF()
```

```{.input}
I
```

```{.output .interp}
Record is out of range.
     ?
GO 9
Called from - ex.prg
Cancel, Ignore, or Suspend? (C, I, or S) Ignore
         2 .T. .F.
```

```{.output .compiled}
         2 .T. .T.
```

At the dot prompt, and in a program under the interpreter, a line
that is a number alone is `GO` to that record, as in dBASE III.

## Adding and changing records {#replace}

`APPEND BLANK` adds a record at the end, every field blank, and makes
it the current one.  `INSERT BLANK` puts one after the current record,
or before it with `BEFORE`, the records after it moving up a number,
as dBASE III does; with an index open it is `APPEND BLANK` (`APPEND`
and `INSERT` without `BLANK` edit the new record at the screen:
[chapter 13](13-screen.md#edit)).  `REPLACE field WITH value [, field WITH value
...]` sets fields of the current record (with a scope or a condition,
of each record they take; chapter 9).  A value of the wrong type is an
error, dBASE III's "Data type mismatch" or Clipper's `DBFNTX/1020`
"Data type error", and is not stored.  Under the interpreter none of
that `REPLACE`'s fields is, as in dBASE III; compiled, the fields
before it are, since Clipper's `REPLACE` is a field assignment
(`FIELD->name := value`) for each.  Text longer than its field is cut
to it; text shorter is padded with blanks.

A number is written as dBASE III writes it, rounded to the field's
decimals, an exact half to the even digit (0.125 to 0.12, and 2.5 to
2 in a field without decimals), and right-aligned.  A number too wide for its field is where
the dialects part again:

- Under the interpreter, as in dBASE III, a number that fits only
  without some of its decimals loses them, one at a time from the
  right: 123456.7 in a field of width 8 with 2 decimals is `123456.7`,
  and 99999.996 is `100000.0`.  A number that does not fit even so is
  the error "Numeric overflow (data was lost)."; the field holds
  asterisks, and reads as an overflow, shown in asterisks across its
  width (and wider, as a number grows).

- Compiled, as Clipper has it, a number that the field cannot hold
  with all its decimals is the error `DBFNTX/1021`, "Data width
  error".  Its default, `Default` in the error box or an `ERRORBLOCK`
  that returns false, fills the field with asterisks, and the field
  then reads as 0.

```{.xbase .run .interp}
DBCREATE("people", {{"AGE", "N", 3, 0}, {"PAID", "N", 8, 2}})
USE people
APPEND BLANK
REPLACE paid WITH 123456.7
? paid
REPLACE paid WITH 99999.996
? paid
REPLACE age WITH 1234
? age, age + 1
```

```{.input}
I
```

```{.output}
123456.7
100000.0
Numeric overflow (data was lost).
                      ?
REPLACE age WITH 1234
Called from - ex.prg
Cancel, Ignore, or Suspend? (C, I, or S) Ignore
*** ****
```

```{.xbase .run .compiled}
DBCREATE("people", {{"AGE", "N", 3, 0}, {"PAID", "N", 8, 2}})
USE people
APPEND BLANK
ERRORBLOCK({|e| QOut(e:subSystem, e:subCode, e:description), .F.})
REPLACE paid WITH 123456.7
? paid
REPLACE age WITH 1234
? age
```

```{.output}
DBFNTX       1021 Data width error
    0.00
DBFNTX       1021 Data width error
  0
```

## Deleting records {#delete}

`DELETE` marks the current record deleted (with a scope or a
condition, each record they take), and `RECALL` takes the mark off.
`DELETED()` says whether the current record is marked.  A deleted
record is still in the table, still counted by `RECCOUNT()`, and still
read, unless `SET DELETED ON` hides it from the commands that move
through the table.  `LIST` shows it with `*` after its number.

`PACK` takes the deleted records out of the table for good, and the
rest are numbered again from 1.  `ZAP` takes out every record, deleted
or not; the table is then empty, at record 1 with `BOF()` and `EOF()`
both true.  Under `SET SAFETY ON` (the interpreter's default, as
dBASE III's) `ZAP` asks first.

```{.xbase .run}
SET SAFETY OFF
DBCREATE("nums", {{"N", "N", 3, 0}})
USE nums
FOR i = 1 TO 4
   APPEND BLANK
   REPLACE n WITH i * 10
NEXT
GO 2
DELETE
? DELETED(), RECCOUNT()
PACK
? RECCOUNT(), n
ZAP
? RECCOUNT(), RECNO(), BOF(), EOF()
```

```{.output}
.T.          4
         3  10
         0          1 .T. .T.
```

## Work areas and aliases {#areas}

Each open table is in a work area of its own, with its own record
pointer, index and filter.  One area is the current one, the one
commands and field names use.  `SELECT n` makes area `n` current, and
`SELECT 0` the lowest area with nothing open in it; `USE name NEW`
opens a table in that area.  `SELECT()` is the number of the current
area.

Under the interpreter there are 10 areas, as in dBASE III, also
called `A` to `J`; compiled there are 250, as in Clipper, and
`SELECT(alias)` gives the area with that alias, 0 if there is none.
An area past the last is an error.

A table's alias is its name unless `USE ... ALIAS` gives another.
`SELECT alias` makes its area current, and `alias->field` reads a
field of the current record in that area without selecting it.
`ALIAS()` is the current area's alias.

```{.xbase .run}
DBCREATE("people", {{"NAME", "C", 12, 0}})
DBCREATE("items", {{"CODE", "C", 4, 0}})
USE people
APPEND BLANK
REPLACE name WITH "Ada"
SELECT 2
USE items ALIAS stock
APPEND BLANK
REPLACE code WITH "A1"
? ALIAS(), code, people->name
SELECT people
? ALIAS(), name, stock->code, SELECT()
```

```{.output}
STOCK A1   Ada         
PEOPLE Ada          A1            1
```

`CLOSE DATABASES` closes the tables of every area and makes area 1
current.

## Memo fields {#memos}

A memo field holds text of any length.  The record holds only where
the text starts in the `.DBT` file, in 512-byte blocks, and the text
ends at the byte 26 (Ctrl-Z) that dBASE III writes after it.  Both
programs read and write `.DBT` files as dBASE III does.

dBASE III PLUS treats a memo as something to edit, not a string: it
cannot be given a string with `REPLACE` (it is "Data type mismatch")
nor used in an expression ("Operation with Memo field invalid"), and
is written to only from its editor.  Clipper treats it as a string,
and so do both programs here.  A program that uses a memo as a string
runs under the interpreter, then, where dBASE III would refuse it.

`TYPE()` of a memo field's name is `M`.  `LIST` and `DISPLAY` of a
memo field named in them show its text, under the interpreter in a
column as wide as `SET MEMOWIDTH` (50 unless set), the words
wrapped and its lines one under another, as dBASE III shows it; with
all the fields (no list given), a memo shows as `Memo`.

```{.xbase .run .interp}
DBCREATE("notes", {{"TITLE", "C", 10, 0}, {"BODY", "M", 10, 0}})
USE notes
APPEND BLANK
REPLACE title WITH "fox", body WITH ;
   "The quick brown fox jumps over the lazy dog." + ;
   CHR(13) + CHR(10) + "Second paragraph."
? LEN(body), TYPE("body")
SET MEMOWIDTH TO 20
LIST title, body
GO TOP
DISPLAY
```

```{.output}
        63 M
Record#  title      body
      1  fox        The quick brown fox
                    jumps over the lazy
                    dog.
                    Second paragraph.

Record#  TITLE      BODY
      1  fox        Memo
```

## Structures {#structures}

`COPY STRUCTURE TO file [FIELDS list]` makes an empty table with the
fields of the one open, or those the list names in its order.
`COPY STRUCTURE EXTENDED TO file` makes a table whose records describe
the open one's fields, one record each, in four fields: `FIELD_NAME`,
`FIELD_TYPE`, `FIELD_LEN` and `FIELD_DEC`.  `CREATE file FROM
extended` makes a table from such a description and opens it, so a
program can make a table by writing its structure as records:

```{.xbase .run}
SET SAFETY OFF
DBCREATE("people", {{"NAME", "C", 12, 0}, {"AGE", "N", 3, 0}})
USE people
COPY STRUCTURE EXTENDED TO struc
USE struc
APPEND BLANK
REPLACE field_name WITH "PAID", field_type WITH "N", ;
   field_len WITH 8, field_dec WITH 2
CREATE built FROM struc
? FCOUNT(), FIELD(3)
COPY STRUCTURE TO two FIELDS age, name
USE two
? FCOUNT(), FIELD(1), FIELD(2)
```

```{.output}
         3 PAID
         2 AGE NAME
```

Clipper's `DBSTRUCT()` gives the same description as an array, each
element `{name, type, width, decimals}`, the array `DBCREATE()` takes;
`FIELDNAME(n)` (or `FIELD(n)`), `FIELDPOS(name)` and `FCOUNT()` give
a field's name, a name's number, and how many there are.

```{.xbase .run}
DBCREATE("people", {{"NAME", "C", 12, 0}, {"PAID", "N", 8, 2}})
USE people
a = DBSTRUCT()
? LEN(a), a[2][1], a[2][2], a[2][3], a[2][4], FIELDPOS("PAID")
```

```{.output}
         2 PAID N          8          2          2
```
