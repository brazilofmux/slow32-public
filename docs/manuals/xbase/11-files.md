# Between tables and files

Records travel between tables, and between a table and a text file,
with a few commands: `COPY TO` writes a table's records out, `APPEND
FROM` reads them in, `TOTAL` writes one record for each key, `JOIN`
one for each pair of records from two tables, and `UPDATE` changes one
table's records from another's.  Files are copied, renamed and erased
with commands of their own, and Clipper's file functions read and
write a file's bytes.

The examples use this program to make their table:

```{.file name="mkstaff.prg"}
SET SAFETY OFF
DBCREATE("staff", {{"NAME", "C", 10, 0}, {"DEPT", "C", 5, 0}, ;
   {"AGE", "N", 3, 0}, {"HIRED", "D", 8, 0}, {"ACTIVE", "L", 1, 0}})
USE staff
APPEND BLANK
REPLACE name WITH "Ada", dept WITH "SALES", age WITH 36, ;
   hired WITH CTOD("03/12/85"), active WITH .T.
APPEND BLANK
REPLACE name WITH "Brian", dept WITH "ADMIN", age WITH 7, ;
   hired WITH CTOD("01/01/86")
APPEND BLANK
REPLACE name WITH "Cy", dept WITH "SALES", age WITH 52, ;
   hired WITH CTOD("07/20/84"), active WITH .T.
APPEND BLANK
REPLACE name WITH "Dot", dept WITH "ADMIN", age WITH 41, ;
   hired WITH CTOD("09/15/83"), active WITH .T.
APPEND BLANK
REPLACE name WITH "Eve", dept WITH "DEV", age WITH 29, ;
   hired WITH CTOD("02/04/87")
GO TOP
```

## COPY TO {#copy}

`COPY TO file` writes the records of the open table to a new table,
`file.DBF`, with the same structure (and a `.DBT` for its memo
fields).  `FIELDS list` keeps only those fields, in that order.  A
scope, `FOR` and `WHILE` choose the records as they choose them for
`LIST` ([chapter 9](09-records.md#scopes)), all of them by default;
the walk is in the controlling index's order, and passes over the
records `SET DELETED ON` and `SET FILTER` hide.  The clauses may come
in any order.  `SET SAFETY ON` asks before writing over a file that is
there (the interpreter only, as in [chapter 8](08-tables.md)).

```{.xbase .run}
DO mkstaff
COPY TO older FIELDS name, age FOR age > 40
USE older
LIST name, age
```

```{.output .interp}
Record#  name       age
      1  Cy          52
      2  Dot         41
```

```{.output .compiled}
      1  Cy          52 
      2  Dot         41 
```

`COPY TO file SDF` writes a text file instead, `file.TXT` unless the
name has an extension of its own: a line for each record, the fields
one after another at their widths, with no separator.  A date is
written `YYYYMMDD`, a logical `T` or `F`, and a memo field as blanks.

`COPY TO file DELIMITED` writes a line for each record with the fields
separated by commas: a character field in double quotes with its
trailing blanks taken off, a number without its leading blanks, a date
`YYYYMMDD`, a logical as it is stored (`T` or `F`, blank when it was
never given a value), and memo fields left out.  `DELIMITED WITH c`
puts the character `c` around character fields in place of the double
quote; `DELIMITED WITH BLANK` separates the fields with one blank and
puts nothing around them.  `TYPE SDF` and `TYPE DELIMITED` are other
spellings of `SDF` and `DELIMITED`.

```{.xbase .run}
DO mkstaff
COPY TO s1.dat SDF FIELDS name, hired, active NEXT 2
GO TOP
COPY TO d1.dat DELIMITED FIELDS name, age, hired, active NEXT 2
GO TOP
COPY TO b1.dat DELIMITED WITH BLANK FIELDS name, age NEXT 2
TYPE s1.dat
TYPE d1.dat
TYPE b1.dat
```

```{.output}
Ada       19850312T
Brian     19860101F

"Ada",36,19850312,T
"Brian",7,19860101,

Ada 36
Brian 7
```

dBASE III ends each text file it writes with a `^Z` (`CHR(26)`), DOS's
end-of-file mark, and so does Clipper; these files end with their last
line, as text files do on the machines they are written on.  Both
programs stop reading a text file at a `^Z`.

## APPEND FROM {#append-from}

`APPEND FROM file` adds records to the open table from another table,
`file.DBF`.  Each field of the other table goes into the field with
its name, if there is one; fields of either table without a partner
are passed over, and a new record's other fields are blank.  The open
table's indexes are kept current.

The interpreter takes `FOR` and nothing else, as dBASE III PLUS
does: a scope, `WHILE` and `FIELDS` are the error "Unrecognized
phrase/keyword in command".  `FOR` is asked of each new record after
its fields are filled, and the record is taken back when it is false,
so `FOR` sees the fields by their names in the open table and
`RECNO()` is the new record's number.  A deleted record of the other
table is appended, not deleted, unless `SET DELETED` is `ON`.

```{.xbase .run .interp}
DO mkstaff
COPY STRUCTURE TO newstaff
USE newstaff
APPEND FROM staff FOR dept = "SALES"
APPEND FROM staff FOR RECNO() < 4
LIST name, dept
ON ERROR ? MESSAGE()
APPEND FROM staff NEXT 2
ON ERROR
```

```{.output}
Record#  name       dept
      1  Ada        SALES
      2  Cy         SALES
      3  Ada        SALES

Unrecognized phrase/keyword in command.
```

A compiled program takes Clipper's clauses: `FIELDS list` (the fields
to take), a scope (`NEXT n` the first `n` records, `RECORD n` one),
`WHILE` and `FOR`, all asked of the other table's records, in its
natural order.  A deleted record is appended deleted, unless `SET
DELETED` is `ON`, when it is not appended.

```{.xbase .run .compiled}
DO mkstaff
DELETE RECORD 2
COPY STRUCTURE TO newstaff
USE newstaff
APPEND FROM staff WHILE age < 50
APPEND FROM staff FIELDS name FOR RECNO() > 4
LIST name, age, DELETED()
```

```{.output}
      1  Ada         36 .F. 
      2 *Brian        7 .T. 
      3  Eve          0 .F. 
```

Fields of one name may differ in type or size.  Character fields are
cut or padded to the new width, and a number is rounded to the new
field's decimals; a number too wide for its field is written as
asterisks.  Between types, the interpreter converts as dBASE III
does:

| From | To | What is stored |
|-----------|-----------|--------------------------------------------------|
| character | numeric | `VAL()` of the text |
| numeric | character | the number at the right, leading blanks dropped to fit, then cut at the right |
| date | character | `DTOC()` of the date |
| logical | character | its letter, `T` or `F` |
| character | logical | the text's first character, true when it is `T`, `t`, `Y` or `y` |
| anything else | | blank |

A compiled program wants each field of the same type in both, as
Clipper does: a field of another type is the error `DBFNTX/1020`,
"Data type error", and a number too wide for its field `DBFNTX/1021`,
"Data width error".

`APPEND FROM file SDF` and `APPEND FROM file DELIMITED [WITH c |
WITH BLANK]` read a text file, `file.TXT` unless the name has an
extension, in the forms `COPY TO` writes.  An SDF line is cut at the
fields' widths, its characters stored as they are; a short line leaves
the rest blank.  A `DELIMITED` line's fields go into the table's
fields in order, by position: the text between the delimiters, or up
to the next comma when there are none; a number as `VAL()` reads it, a
date as `YYYYMMDD`, and a logical as its first character.  A line with
fewer fields leaves the rest blank, and fields past the table's are
dropped.  Reading stops at a `^Z`.  `FOR` (and, compiled, the scope
and `WHILE`) is asked of each new record.

```{.xbase .run}
DO mkstaff
COPY TO staff.dat DELIMITED
COPY STRUCTURE TO newstaff
USE newstaff
APPEND FROM staff.dat DELIMITED FOR age > 30
LIST name, age, hired, active
```

```{.output .interp}
Record#  name       age hired    active
      1  Ada         36 03/12/85 .T.
      2  Cy          52 07/20/84 .T.
      3  Dot         41 09/15/83 .T.
```

```{.output .compiled}
      1  Ada         36 03/12/85 .T. 
      2  Cy          52 07/20/84 .T. 
      3  Dot         41 09/15/83 .T. 
```

## TOTAL {#total}

`TOTAL ON key TO file` writes a table with the open table's structure
and one record for each run of records with the same key: the numeric
fields summed over the run, the other fields those of its first
record.  The runs are the key's as the records come, so the table
should be indexed or sorted on the key.  `FIELDS list` sums only the
numeric fields named (the others are the first record's); a scope,
`FOR` and `WHILE` choose the records summed.

```{.xbase .run}
DO mkstaff
INDEX ON dept TO bydept
TOTAL ON dept TO deptage FIELDS age
USE deptage
LIST name, dept, age
```

```{.output .interp}
Record#  name       dept  age
      1  Brian      ADMIN  48
      2  Eve        DEV    29
      3  Ada        SALES  88
```

```{.output .compiled}
      1  Brian      ADMIN  48 
      2  Eve        DEV    29 
      3  Ada        SALES  88 
```

## JOIN {#join}

`JOIN WITH alias TO file FOR condition` writes a table with a record
for each pair of records, one from the current work area and one from
the work area `alias`, for which the condition is true.  The new
table has the current table's fields and then the other's, those of a
name already taken left out, unless `FIELDS list` names them; a field
of the other table is named `alias->field`.

```{.xbase .run}
DO mkstaff
DBCREATE("depts", {{"DEPT", "C", 5, 0}, {"BOSS", "C", 10, 0}})
USE depts
APPEND BLANK
REPLACE dept WITH "SALES", boss WITH "Rae"
APPEND BLANK
REPLACE dept WITH "DEV", boss WITH "Lou"
USE staff
SELECT 2
USE depts
SELECT 1
JOIN WITH depts TO bosses FOR dept = depts->dept ;
   FIELDS name, depts->boss
USE bosses
LIST name, boss
```

```{.output .interp}
Record#  name       boss
      1  Ada        Rae       
      2  Cy         Rae       
      3  Eve        Lou       
```

```{.output .compiled}
      1  Ada        Rae        
      2  Cy         Rae        
      3  Eve        Lou        
```

## UPDATE {#update}

`UPDATE ON key FROM alias REPLACE field WITH value [, field WITH
value ...]` changes records of the open table from those of the work
area `alias`: each record there, in its order, gives its `REPLACE`s to
the record here with the same key field, with the other area's record
current, so that `alias->field` reads it.  Several records with one key
update the same record in turn.

The two tables are merged, as dBASE III and Clipper do it: both are
walked from the top in the key's order, the open table indexed on the
key field or sorted on it, and the other sorted on it too.  A key the
open table has walked past finds nothing.  With `RANDOM` the other
table may be in any order: each key is sought in the open table's
index, and without one `RANDOM` is the error "Database is not
indexed".  After `UPDATE` the other work area is at its end, and this
one on the last record updated.

```{.xbase .run}
DO mkstaff
DBCREATE("raises", {{"NAME", "C", 10, 0}, {"AGE", "N", 3, 0}})
USE raises
APPEND BLANK
REPLACE name WITH "Cy", age WITH 1
APPEND BLANK
REPLACE name WITH "Ada", age WITH 2
APPEND BLANK
REPLACE name WITH "Cy", age WITH 3
USE staff
INDEX ON name TO byname
SELECT 2
USE raises
SELECT 1
UPDATE ON name FROM raises REPLACE age WITH age + raises->age
LIST name, age
UPDATE ON name FROM raises REPLACE age WITH 0 RANDOM
LIST name, age
```

```{.output .interp}
Record#  name       age
      1  Ada         36
      2  Brian        7
      3  Cy          56
      4  Dot         41
      5  Eve         29

Record#  name       age
      1  Ada          0
      2  Brian        7
      3  Cy           0
      4  Dot         41
      5  Eve         29
```

```{.output .compiled}
      1  Ada         36 
      2  Brian        7 
      3  Cy          56 
      4  Dot         41 
      5  Eve         29 
      1  Ada          0 
      2  Brian        7 
      3  Cy           0 
      4  Dot         41 
      5  Eve         29 
```

`Ada` comes after `Cy` in `raises`; the merge has passed `Ada` when it
comes to it, and only `RANDOM` updates her.

## Files {#files}

These commands work on whole files, of any kind:

| Command | What it does |
|-----------------------------|------------------------------------------|
| `COPY FILE a TO b` | copies the file `a` to `b`, writing over a file there |
| `RENAME a TO b` | gives the file `a` the name `b` |
| `ERASE a`, `DELETE FILE a` | removes the file `a` |
| `TYPE a [TO PRINT]` | shows the text file `a` |
| `DIR [skeleton]` | lists the tables, or the files the skeleton matches |

The name must be whole, extension and all.  A file that is not there
is error 1 for `COPY FILE`, `RENAME` and `TYPE`, and nothing at all for
`ERASE`, which leaves it as it was.  `RENAME` to a name already taken
is dBASE III's error 7, "File already exists.", and does nothing in a
compiled program, as Clipper's `RENAME` does nothing; neither writes
over the other file.  `COPY FILE` writes over a file there (under
`SET SAFETY ON` the interpreter asks first).

`TYPE` writes the file through the console, as `?` does, so `SET
ALTERNATE` and `SET CONSOLE OFF` have it; `TO PRINT` (`TO PRINTER`)
sends it to the printer as well, and Clipper's `TO FILE name` copies
it to a file.  It starts on a new line, stops at a `^Z`,
and shows the lines without their carriage returns.  `FILE(name)` is
true when the file is there, by its name as typed or in capitals (the
names the commands give the files they make).

`DIR` alone lists the tables in the current directory, and `DIR`
with a directory ending in `/` those in that one, as dBASE III's
`DIR B:` did a drive's: each table's name, its records, the date of
its last update from its header, and its size in bytes.  With a
skeleton, `*` and `?` in it, `DIR` lists the names of the files it
matches, five to a line.  Either way the names are in order, and the
bytes they hold come after them; dBASE III's last line, the bytes left
on the drive, is not shown.  When nothing matches, `DIR` says `None`.

```{.xbase .run}
MEMOWRIT("one.lst", "abc")
MEMOWRIT("two.lst", "abcdef")
DIR *.lst
ERASE one.lst
ERASE two.lst
DIR *.lst
```

```{.output}
one.lst        two.lst

        9 bytes in 2 files.


None
```

`USE` of a file that is there but is not a table is dBASE III's error
15, "Not a dBASE database", and Clipper's `DBFNTX/1012`, "Corruption
detected".

```{.xbase .run .interp}
ON ERROR ? MESSAGE()
COPY FILE mkstaff.prg TO copy.prg
RENAME copy.prg TO mkstaff.prg
? FILE("copy.prg")
ERASE copy.prg
ERASE nosuch.prg
? FILE("copy.prg")
ON ERROR
```

```{.output}
File already exists.
.T.
.F.
```

## Files of bytes {#low-level}

Clipper's file functions open a file of any kind and read and write
its bytes; both programs have them.  A file is opened by `FOPEN()` or
made by `FCREATE()`, which give a handle, a number from 5 (DOS's
first, its standard files being 0 to 4), or -1 when they fail.

| Function | What it does |
|-------------------------------------|-----------------------------------------------|
| `FCREATE(file, [attr])` | makes the file empty (over one there), open to read and write |
| `FOPEN(file, [mode])` | opens it: `mode` 0 to read (the default), 1 to write, 2 both |
| `FREAD(h, @buffer, n)` | reads up to `n` bytes into the buffer; the number read |
| `FREADSTR(h, n)` | up to `n` bytes as a string, stopping at a `CHR(0)` |
| `FWRITE(h, text, [n])` | writes the text (its first `n` bytes); the number written |
| `FSEEK(h, offset, [from])` | moves from the start (0), here (1) or the end (2); the new position |
| `FCLOSE(h)` | closes it: true, or false for a handle not open |
| `FERROR()` | the DOS error of the last of these functions, 0 for none |
| `FERASE(file)`, `FRENAME(a, b)` | remove and rename: 0, or -1 when not done |
| `MEMOREAD(file)` | the whole file as a string ("" when it is not there) |
| `MEMOWRIT(file, text)` | writes the text as the file: true when done |

`FREAD()` fills the buffer from its start and leaves the rest of it as
it was; the buffer must be passed by reference, `@buffer`.  Opening a
file to write leaves what it holds, and the bits of `mode` above 3 (the
sharing modes of a network) are passed over.  `FERROR()` is DOS's
number: 2, file not found; 3, path not found; 4, too many open files;
5, access denied (a write to a file opened to read, a rename to a name
taken); 6, invalid handle.  `FRENAME()` to a name taken is error 5 and
does nothing.  Some 125 files may be open at once, as many as the
machine gives a program, the tables and indexes among them.

```{.xbase .run}
LOCAL h, buf
h := FCREATE("bytes.dat")
? h, FWRITE(h, "Hello, world")
? FCLOSE(h), FCLOSE(h), FERROR()
h := FOPEN("bytes.dat")
buf := SPACE(8)
? FREAD(h, @buf, 5), "[" + buf + "]"
? FSEEK(h, 7), "[" + FREADSTR(h, 5) + "]"
? FWRITE(h, "x"), FERROR()
FCLOSE(h)
? FOPEN("nosuch.dat"), FERROR(), LEN(MEMOREAD("bytes.dat"))
```

```{.output}
         5         12
.T. .F.          6
         5 [Hello   ]
         7 [world]
         0          5
        -1          2         12
```
