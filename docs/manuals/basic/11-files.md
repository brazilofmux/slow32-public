# Files {#files}

A program opens a file under a number, reads or writes it by that number,
and closes it.  There are three kinds:

| | |
|---|---|
| sequential | text, read or written from one end to the other |
| random | records of one length, each read or written by its number |
| binary | bytes, read or written at any place |

## OPEN {#open}

```
OPEN file$ [FOR mode] [ACCESS access] [share] AS [#]n [LEN = length]
OPEN mode$, [#]n, file$ [, length]
```

*n* is the file's number, from 1 to 255, that the other statements use.
`FREEFILE` gives the lowest one not in use.  The *mode* is one of:

| mode | mode$ | |
|---|---|---|
| `INPUT` | `"I"` | a sequential file, to be read; it must exist |
| `OUTPUT` | `"O"` | a sequential file, to be written; what was in it is lost |
| `APPEND` | `"A"` | a sequential file, to be written after what is in it |
| `RANDOM` | `"R"` | a random file |
| `BINARY` | `"B"` | a binary file |

Without `FOR`, the mode is `RANDOM`.  Except for `INPUT`, a file that does
not exist is made.  The second form is the one of older BASICs; only the
first letter of its *mode$* counts, capital or small.

```{.basic .run}
OPEN "NAMES.TXT" FOR OUTPUT AS #1
PRINT #1, "Ada"
PRINT #1, "Grace"
CLOSE #1

OPEN "NAMES.TXT" FOR APPEND AS #1
PRINT #1, "Jean"
CLOSE #1

f = FREEFILE
OPEN "NAMES.TXT" FOR INPUT AS #f
DO UNTIL EOF(f)
    LINE INPUT #f, n$
    PRINT n$; " ";
LOOP
CLOSE #f
PRINT
KILL "NAMES.TXT"
```

```{.output}
Ada Grace Jean 
```

`LEN` is the length of a random file's record, from 1 to 32767 bytes, and
128 when it is not given.  With another mode it is accepted and has no
effect.

`ACCESS READ`, `ACCESS WRITE` or `ACCESS READ WRITE` says what will be
done with a random or binary file.  A `GET` or `PUT` it does not allow is
error 75, `Path/File access error`.  The *share* is `SHARED`, `LOCK READ`,
`LOCK WRITE` or `LOCK READ WRITE`, for programs that run together.  It is
accepted and has no effect here.

A file may be open under two numbers, but not to be opened for `OUTPUT` or
`APPEND` while it is open already; that is error 55, `File already open`.
A number in use cannot be opened again (55 too).

### File names {#file-names}

A name is the host's.  So that programs written for DOS find their files:

- A `\` separates directories, as `/` does.
- A drive's letter is dropped: `"A:DATA.TXT"` is `DATA.TXT`.
- Spaces at the end are dropped.

Names need not fit DOS's eight letters and three.  On a host that tells
capitals from small letters, `DATA.TXT` and `data.txt` are two files.

### Devices {#devices}

These names are no files:

| | |
|---|---|
| `SCRN:`, `CONS:`, `CON` | the screen, for `OUTPUT` |
| `KYBD:` | the keyboard, for `INPUT` |
| `LPT1:`, `LPT1`, `PRN` | the printer, for `OUTPUT`: what `LPRINT` writes to |
| `NUL` | nothing: what is written is lost, and there is nothing to read |

With them a program can choose at run time where its output goes:

```{.basic .run}
to$ = "SCRN:"
OPEN to$ FOR OUTPUT AS #1
PRINT #1, "Total"; TAB(12); USING "##.##"; 9.5
CLOSE #1
```

```{.output}
Total       9.50
```

`COM1:` and `COM2:`, the serial ports, are error 68, `Device unavailable`.

## CLOSE and RESET {#close}

```
CLOSE [[#]n [, [#]n] ...]
RESET
```

`CLOSE` closes the files it names, or every file.  A number that is not
open is passed over.  `RESET` closes every file.  So do the program's end,
`CLEAR` and `RUN`.

## Writing a sequential file {#write-file}

```
PRINT #n, [items] [USING format$; items]
WRITE #n, [item, item ...]
WIDTH #n, columns
```

`PRINT #` writes what `PRINT` would show (section \ref{print}), with
zones, `TAB`, `SPC` and `USING`.  The comma after the number is
required.  `WRITE #` writes its items with commas between them and strings
in quotes, which is the form `INPUT #` reads back.

A line in a file has no end: an item is never moved to the next line
because it does not fit.  After `WIDTH #n, w` the line is *w* columns, from
1 to 255, and works as the screen's does.

Each file has its own column, which `TAB` and the zones use.  It counts up
to 255 and then starts at 0 again, so zones and `TAB` are of use only in
lines shorter than that.

```{.basic .run}
OPEN "ITEMS.TXT" FOR OUTPUT AS #1
WRITE #1, "bolt, long", 12, .35
WRITE #1, "nut", 200, .02
PRINT #1, "washer", 50
CLOSE #1

OPEN "ITEMS.TXT" FOR INPUT AS #1
INPUT #1, item$, n%, price
PRINT item$; n%; price
WHILE NOT EOF(1)
    LINE INPUT #1, l$
    PRINT "["; l$; "]"
WEND
CLOSE #1
KILL "ITEMS.TXT"
```

```{.output}
bolt, long 12  .35 
["nut",200,.02]
[washer         50 ]
```

## Reading a sequential file {#read-file}

```
INPUT #n, variable [, variable] ...
LINE INPUT #n, variable$
INPUT$(count, [#]n)
```

`LINE INPUT #` reads the rest of the line.

`INPUT #` reads one field for each variable and goes on over lines until
it has them all.  Spaces before a field are passed over.  Then:

- A number ends at a space, a comma or the line's end.  It is read as `VAL`
  reads it, so a field that is not a number is 0.  A number too large for
  its variable is error 6, `Overflow`.
- A string that begins with `"` goes to the next `"`, and can have commas
  and line ends in it.
- Any other string ends at a comma or the line's end; the spaces before
  that are dropped.

An empty line is one empty field.

`INPUT$` reads *count* characters as they are, line ends among them.

Reading past the end of the file is error 62, `Input past end of file`.
`EOF(n)` is -1 when nothing more can be read and 0 otherwise, so a loop
tests it before it reads.

```{.basic .run}
OPEN "DATA.TXT" FOR OUTPUT AS #1
PRINT #1, "3 4,five , 6"
PRINT #1, CHR$(34); "a, b"; CHR$(34); ",c"
CLOSE #1
OPEN "DATA.TXT" FOR INPUT AS #1
INPUT #1, a, b, w$, c
INPUT #1, x$, y$
PRINT a; b; "["; w$; "]"; c
PRINT "["; x$; "] ["; y$; "]"; EOF(1)
CLOSE #1
KILL "DATA.TXT"
```

```{.output}
 3  4 [five] 6 
[a, b] [c]-1 
```

### Line ends {#file-line-end}

The end of a line is written as the host writes it, a line feed alone,
where QBasic writes a carriage return and a line feed.  A file read can have
either, or a carriage return alone.  `LOF` and `SEEK` count the bytes there
are, so in a file of text they are smaller here, by one for each line
before the place.

A Control-Z, `CHR$(26)`, ends a file that is read as text, as in DOS.
`APPEND` writes over one it finds in the last 128 bytes.

## Random files {#random-files}

```
GET [#]n [, [record] [, variable]]
PUT [#]n [, [record] [, variable]]
```

A random file is a row of records, numbered from 1.  `PUT` writes a
variable as a record, and `GET` reads one into it.  Without *record* it
is the one after the last one read or written, or the one `SEEK` chose.
The variable can be an array's element, a record's field, or, most often, a
whole record of a `TYPE`:

```{.basic .run}
TYPE entry
    who AS STRING * 10
    age AS INTEGER
END TYPE
DIM e AS entry
OPEN "PEOPLE.DAT" FOR RANDOM AS #1 LEN = LEN(e)
FOR i = 1 TO 3
    READ e.who, e.age
    PUT #1, , e
NEXT
PRINT "records:"; LOF(1) / LEN(e)

GET #1, 2, e
e.age = e.age + 1
PUT #1, 2, e
FOR i = LOF(1) / LEN(e) TO 1 STEP -1
    GET #1, i, e
    PRINT RTRIM$(e.who); e.age; " ";
NEXT
PRINT
CLOSE #1
KILL "PEOPLE.DAT"
DATA Ada, 36, Grace, 85, Jean, 82
```

```{.output}
records: 3 
Jean 82  Grace 86  Ada 36  
```

| what | its bytes in the file |
|---|---|
| `INTEGER` | 2, the low one first |
| `LONG`, `SINGLE` | 4 |
| `DOUBLE` | 8 |
| `STRING * n` | *n* |
| a string | 2 with its length, then its characters |
| a record | its fields', in order |

What is written may be shorter than the record; the rest of the record
keeps what it had.  If it is longer, it is error 59, `Bad record length`,
and nothing is written.  A record number below 1 is error 63, `Bad record
number`.

`GET` of a record that is not there is no error: the variable gets zeros,
and `EOF` is then -1.  `EOF` of a random or binary file tells only that:
whether the last `GET` found less than it asked for.

### The record buffer: FIELD {#field}

```
FIELD [#]n, width AS variable$ [, width AS variable$] ...
LSET variable$ = string$
RSET variable$ = string$
```

Each random file has a buffer of one record.  `GET` and `PUT` without a
variable read a record into it and write it.  `FIELD` lays string
variables over it, one after another from its first byte, each *width*
bytes long.  More than one `FIELD` can lay out the same buffer.  This is how
BASICs without `TYPE` had records.

`LSET` puts a string at the left of such a variable, `RSET` at its right,
with spaces in the rest; a string too long is cut.  They write into the
buffer, and so does `MID$` as a statement.  A number goes in and out as a
string, by `MKI$` and `CVI` and their relatives (chapter 9).

```{.basic .run}
OPEN "STOCK.DAT" FOR RANDOM AS #1 LEN = 12
FIELD #1, 8 AS nam$, 4 AS count$
LSET nam$ = "bolt": LSET count$ = MKL$(70000)
PUT #1, 1
LSET nam$ = "nut": LSET count$ = MKL$(12)
PUT #1, 2
GET #1, 1
PRINT nam$; CVL(count$)
CLOSE #1
KILL "STOCK.DAT"
```

```{.output}
bolt     70000 
```

An ordinary assignment does not do this: after `nam$ = "nail"` the
variable is a string of its own and no longer part of the buffer.  An
assignment *from* it copies it.  When the file is closed, the variables are
empty strings.

A `FIELD` longer than the record is error 50, `FIELD overflow`.  While a
file has a `FIELD`, a `GET` or `PUT` with a variable is error 56, `FIELD
statement active`.  A `STRING * n` cannot be in a `FIELD`.

`PRINT #` and `WRITE #` to a random file write into its buffer, from its
first byte after each `GET` and `PUT`, and `INPUT #`, `LINE INPUT #` and
`INPUT$` read from it.  Past its end is error 50.  Lines in it end with a
carriage return and a line feed on every host, and `WRITE #` puts its line
end at the end of the record.

## Binary files {#binary-files}

In a binary file *record* is the place of a byte, from 1, and `GET` and
`PUT` go on from where the last one ended.  A variable has the same bytes as
in a random file, with one difference: a string that is not a `STRING * n`
has no length before it.  `PUT` writes its characters, and `GET` reads as
many as the variable has at that time.

```{.basic .run}
OPEN "BYTES.BIN" FOR BINARY AS #1
a$ = "SLOW-32": i% = 513
PUT #1, , a$
PUT #1, , i%
b$ = SPACE$(4)
GET #1, 1, b$
PRINT b$; SEEK(1); LOF(1)
b$ = " "
FOR p = 8 TO 9
    GET #1, p, b$
    PRINT ASC(b$);
NEXT
GET #1, , b$
PRINT EOF(1)
CLOSE #1
KILL "BYTES.BIN"
```

```{.output}
SLOW 5  9 
 1  2 -1 
```

`INPUT$` reads from a binary file too; at its end it gives as many
characters as there are.  `PRINT #` and `INPUT #` are error 54, `Bad file
mode`.

A `PUT` beyond the end of the file makes it longer, with zeros in
between.  A file can be 2 gigabytes less 32 kilobytes long.

## Places in a file {#places}

| | |
|---|---|
| `SEEK #n, p` | makes *p* the next place |
| `SEEK(n)` | the next place: a random file's record, else a byte, from 1 |
| `LOC(n)` | the last record or byte read or written |
| `LOF(n)` | the length in bytes |
| `EOF(n)` | -1 at the end, else 0 |
| `FILEATTR(n, 1)` | the mode: 1 `INPUT`, 2 `OUTPUT`, 4 `RANDOM`, 8 `APPEND`, 32 `BINARY` |
| `FILEATTR(n, 2)` | a number that stands for the host's handle |

In a sequential file `LOC` counts blocks of 128 bytes, and the first one
counts from the time a file is opened for `INPUT`.

The functions take the number without a `#`; only `INPUT$` can have one.

## LOCK and UNLOCK {#lock}

```
LOCK [#]n [, record | [first] TO last]
UNLOCK [#]n [, record | [first] TO last]
```

These keep other programs from a file or some of its records.  Here a
program has its files to itself.  The statements are checked (an open file,
and in a random file records from 1 up) and do nothing.

## Files and directories {#directories}

| | |
|---|---|
| `KILL file$` | deletes a file, or every file that matches a pattern |
| `NAME old$ AS new$` | gives a file or directory another name, or another place |
| `MKDIR dir$` | makes a directory |
| `RMDIR dir$` | removes an empty one |
| `CHDIR dir$` | makes one the current directory |
| `FILES [pattern$]` | lists the files on the screen |

In a pattern `*` stands for any characters and `?` for any one, capitals
and small letters are the same, and `*.*` is every file.  Only `KILL` and
`FILES` take one.

`KILL` deletes at once, and there is no way back.  `KILL "*.*"` deletes
every file of the current directory.

```{.basic .run}
MKDIR "WORK"
OPEN "WORK\A.TMP" FOR OUTPUT AS #1
CLOSE #1
NAME "WORK\A.TMP" AS "WORK\B.TXT"
CHDIR "WORK"
OPEN "B.TXT" FOR APPEND AS #1
PRINT LOF(1)
CLOSE #1
CHDIR ".."
KILL "WORK\*.TXT"
RMDIR "WORK"
```

```{.output}
 0 
```

`FILES` writes the directory's path first.  It lists files in order of
their names, four to a line, marks directories with `<DIR>`, and does
not give the free space, which QBasic does.

`DIR$`, `CURDIR$` and `FILEEXISTS`, which QBasic does not have, are in
chapter 15.

## Errors {#file-errors}

The errors of files can be handled like any others (chapter 13).  A common
use is to find out whether a file is there:

```{.basic .run}
ON ERROR GOTO handler
OPEN "NOTHERE.TXT" FOR INPUT AS #1
IF missing THEN PRINT "no such file"
OPEN "NODIR\A.TXT" FOR OUTPUT AS #1
END

handler:
IF ERR = 53 THEN missing = -1 ELSE PRINT "error"; ERR
RESUME NEXT
```

```{.output}
no such file
error 76 
```

| | | |
|---|---|---|
| 50 | `FIELD overflow` | past the end of a random file's buffer |
| 52 | `Bad file name or number` | a number not open, or not from 1 to 255; an empty name |
| 53 | `File not found` | |
| 54 | `Bad file mode` | a statement the file's mode does not have |
| 55 | `File already open` | also `KILL` or `NAME` of an open file |
| 56 | `FIELD statement active` | |
| 58 | `File already exists` | `NAME` to a name in use |
| 59 | `Bad record length` | |
| 61 | `Disk full` | |
| 62 | `Input past end of file` | also reading a file open for `OUTPUT` or `APPEND` |
| 63 | `Bad record number` | |
| 64 | `Bad file name` | a pattern, a colon or `CHR$(0)` in it |
| 67 | `Too many files` | more than the host allows |
| 68 | `Device unavailable` | |
| 75 | `Path/File access error` | a directory opened; `MKDIR` of one that exists |
| 76 | `Path not found` | |
