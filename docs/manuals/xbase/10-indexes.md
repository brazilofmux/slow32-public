# Indexes

An index puts a table's records in the order of a key, an expression
evaluated for each record, without moving them: `SKIP`, `GO TOP`,
`LIST` and the other walks of chapter 9 then go in the key's order,
and `SEEK` goes to a record by its key at once.  An index is a file of
its own, an `.NDX` file as dBASE III PLUS writes it, kept current as
records are added and changed.  This chapter covers making and opening
indexes, keys, `SEEK` and `FIND`, `UNIQUE`, and `SORT`, which writes
the records in order to a new table instead.

The examples use this program to make their table:

```{.file name="mkstaff.prg"}
SET SAFETY OFF
DBCREATE("staff", {{"NAME", "C", 10, 0}, {"DEPT", "C", 5, 0}, ;
   {"AGE", "N", 3, 0}, {"HIRED", "D", 8, 0}})
USE staff
APPEND BLANK
REPLACE name WITH "Ada", dept WITH "SALES", age WITH 36, ;
   hired WITH CTOD("03/12/85")
APPEND BLANK
REPLACE name WITH "Brian", dept WITH "ADMIN", age WITH 7, ;
   hired WITH CTOD("01/01/86")
APPEND BLANK
REPLACE name WITH "Cy", dept WITH "SALES", age WITH 52, ;
   hired WITH CTOD("07/20/84")
APPEND BLANK
REPLACE name WITH "Dot", dept WITH "ADMIN", age WITH 41, ;
   hired WITH CTOD("09/15/83")
APPEND BLANK
REPLACE name WITH "Eve", dept WITH "DEV", age WITH 29, ;
   hired WITH CTOD("02/04/87")
GO TOP
```

## Making an index {#index-on}

`INDEX ON key TO name` evaluates the key for every record, deleted
records too, and writes the index to `name.NDX` (the extension is
added when the name has none).  The indexes open in the work area are
closed, the new one is opened in their place, and the pointer goes to
its first record.  Under the interpreter with `SET TALK ON` it says
how many records it indexed, as dBASE III does.

```{.xbase .run}
DO mkstaff
INDEX ON name TO byname
? RECNO(), name
LIST name, age
INDEX ON age TO byage
GO TOP
? name
GO BOTTOM
? name
SKIP -1
? name
```

```{.output .interp}
         1 Ada       
Record#  name       age
      1  Ada         36
      2  Brian        7
      3  Cy          52
      4  Dot         41
      5  Eve         29

Brian     
Cy        
Dot       
```

```{.output .compiled}
         1 Ada       
      1  Ada         36 
      2  Brian        7 
      3  Cy          52 
      4  Dot         41 
      5  Eve         29 
Brian     
Cy        
Dot       
```

A key may be character, numeric or date: numbers go in numeric order,
dates in date order with blank dates first.  A compound key is made by
joining strings, a number turned into one with `STR()` and a date with
`DTOC()` (or `DTOS()`, compiled, whose year comes first):

```{.xbase .run}
DO mkstaff
INDEX ON dept + name TO bydept
LIST dept, name
INDEX ON hired TO byhired
GO TOP
? name, hired
```

```{.output .interp}
Record#  dept  name
      2  ADMIN Brian     
      4  ADMIN Dot       
      5  DEV   Eve       
      1  SALES Ada       
      3  SALES Cy        

Dot        09/15/83
```

```{.output .compiled}
      2  ADMIN Brian      
      4  ADMIN Dot        
      5  DEV   Eve        
      1  SALES Ada        
      3  SALES Cy         
Dot        09/15/83
```

A logical key is Clipper's; dBASE III refuses one ("Operation with
Logical field invalid"), and here both take it, false before true.
A memo field is no key.

## Key lengths {#key-length}

Every key in an index has the same length, fixed when the index is
made.  A numeric or date key is a number of eight bytes.  A character
key's length comes from the form of the expression, as dBASE III
PLUS takes it, not from any record's value:

| Expression | Its length |
|------------------------------|------------------------------------|
| a character field | its width |
| a string, or a variable holding one | its length |
| `a + b`, `a - b` | the two lengths added |
| `TRIM(s)`, `LTRIM(s)`, `RTRIM(s)`, `UPPER(s)`, `LOWER(s)` | `s`'s |
| `SUBSTR(s, i, n)`, `LEFT(s, n)`, `RIGHT(s, n)` | `n`, a constant; else `s`'s |
| `SUBSTR(s, i)` | `s`'s |
| `STR(x, n)`, `SPACE(n)` | `n`, a constant |
| `STR(x)` | 10 |
| `IIF(c, a, b)` | the longer of `a` and `b` |
| `DTOC(d)`, `TIME()` | 8 |
| `CDOW(d)`, `CMONTH(d)` | 9 |
| `REPLICATE(s, n)`, `TRANSFORM(x, p)` | 10 |
| `CHR(n)` | 1 |

Of any other form, the length is the longest key among the records
when the index is made.  A key shorter than its length is padded with
blanks, and a longer one is cut short.  So `INDEX ON TRIM(name)` makes
keys as wide as the field, and a record added later with a longer name
keeps all of it:

```{.xbase .run}
DO mkstaff
INDEX ON TRIM(name) TO tn
APPEND BLANK
REPLACE name WITH "Charlotte"
SEEK "Charlotte"
? FOUND(), RECNO()
SEEK "Charles"
? FOUND(), RECNO()
```

```{.output}
.T.          6
.F.          7
```

A key may be 100 characters at most; a longer one is the error "Index
is too big (100 char maximum)" (dBASE III's 23; compiled,
`DBFNTX/1027`, "Limit exceeded"), and no index is made.

Two differences from dBASE III, both where dBASE III's own is of no
use:

- dBASE III gives `STR()` without a length, and `LEFT()`, `RIGHT()`
  and `SPACE()` whose length is not a constant, a key of one
  character, so that `INDEX ON STR(age)` holds the first character of
  `STR(age)`, a blank, for every record.  Here `STR()` is 10 and the
  others as above.
- dBASE III ends a key shorter than its length with a NUL, and leaves
  what was in its buffer after it, where here it is padded with
  blanks.  Each reads the other's files, and a key read from dBASE
  III's ends at its NUL.  The two differ in one order: dBASE III takes
  a key equal to one that it begins (`"Cy"` and `"Cy Z"` under
  `TRIM(name)`), and keeps such keys in the order they came, where here
  the shorter comes first.

## Opening and keeping indexes {#opening}

`USE table INDEX a, b, ...` opens a table with up to seven indexes
under the interpreter, as dBASE III does, and fifteen compiled, as
Clipper does; one more is dBASE III's error 28, "Too many indices.", or
Clipper's DBFNTX/1027, "Limit exceeded", with the ones before it
open.  And `SET INDEX TO a, b, ...` opens them for the table in use (`SET
INDEX TO` alone, or `CLOSE INDEXES`, closes them).  The first is the
controlling index, the order the walks take; `SET ORDER TO n` makes
the `n`th the controlling one, and `SET ORDER TO 0` (or `TO` alone)
leaves the records in their own order with the indexes still open.
`NDX(n)` is the name of the `n`th index, "" when there is none.

Every open index is kept current: a record added, or a key field
changed with `REPLACE`, moves in each of them.  An index that was
closed while its table changed no longer fits it; `REINDEX` makes the
open indexes again from their keys.

```{.xbase .run .interp}
DO mkstaff
INDEX ON dept TO bydept
INDEX ON name TO byname
USE staff INDEX byname, bydept
APPEND BLANK
REPLACE name WITH "Abe", dept WITH "ZOO"
GO TOP
? name
SET ORDER TO 2
GO BOTTOM
? name, dept
SET ORDER TO 0
GO BOTTOM
? name
? NDX(1), NDX(2)
```

```{.output}
Abe       
Abe        ZOO  
Abe       
BYNAME.NDX BYDEPT.NDX
```

`SET ORDER TO` past the indexes open is dBASE III's error "Invalid
index number" (106); compiled, as in Clipper, the order stays as it
was.  Under the interpreter `NDX()` gives the name in capitals with no
drive, where dBASE III writes `C:byname.ndx`.

A compiled program has Clipper's functions besides: `DBCREATEINDEX(
file, key, block, [unique])` is `INDEX ON`, `DBSETINDEX(file)` opens
one more index, `DBSETORDER(n)` is `SET ORDER TO`, `DBCLEARINDEX()`
closes them and `DBREINDEX()` is `REINDEX`; `INDEXORD()` is the
controlling index's number and `INDEXKEY(n)` the key of the `n`th (0,
the controlling one).  `INDEXEXT()` is `.NDX`, the files being dBASE
III's (Clipper's own DBFNTX writes `.NTX`).

Clipper 5.2's order functions are there too, as its DBFNDX driver has
them: each `.NDX` file is an "order bag" holding one "order", and the
order and the bag are both named for the file, without its directory
or extension.  An order is given by its name or by its number in the
list; a bag, where one may be given, limits the search to its order.

| Function | What it does |
|--------------------------------------|------------------------------------|
| `ORDCREATE(bag, [order], key, [block], [unique])` | makes the index, adds it to the list, controlling |
| `ORDLISTADD(bag)` | opens one more; the controlling one stays |
| `ORDLISTCLEAR()` | closes them all |
| `ORDLISTREBUILD()` | `REINDEX` |
| `ORDSETFOCUS([order])` | the controlling order's name, then makes `order` it (0, none) |
| `ORDNAME(n, [bag])` | the `n`th order's name, "" if none |
| `ORDNUMBER(order, [bag])` | its number; an error if it is not open |
| `ORDKEY(order, [bag])` | its key |
| `ORDFOR(order, [bag])` | its `FOR` condition, "" if none |
| `ORDBAGNAME(order)` | the bag it is in |
| `ORDBAGEXT()` | `.NDX` |
| `ORDDESTROY(order, [bag])` | the error `DBFNTX` 30, "Unsupported operation" |

`unique` and the `unique` of `DBCREATEINDEX()` say whether the index is
unique, `SET UNIQUE` when they are not given.  A name `ORDSETFOCUS()`
does not find leaves the order as it was.  The error for an order
`ORDNUMBER()` does not find is an argument error, the guide naming no
code for it.  `ORDDESTROY()` takes an order out of a bag of several,
which a DBFNDX bag never is, and the guide says DBFNDX does not support
it.

```{.xbase .run .compiled}
DO mkstaff
ORDCREATE("byname", , "name")
ORDCREATE("bydept", , "dept + name")
? INDEXORD(), ORDNAME(1), ORDNAME(2), ORDKEY("bydept")
? ORDSETFOCUS("byname"), ORDSETFOCUS(), ORDNUMBER("bydept")
GO TOP
? name
ORDLISTCLEAR()
ORDLISTADD("bydept")
GO TOP
? ORDNAME(1), name
```

```{.output}
         2 BYNAME BYDEPT dept + name
BYDEPT BYNAME          2
Ada       
BYDEPT Brian     
```

## SEEK and FIND {#seek}

`SEEK expression` goes to the first record whose key is the
expression's value, in the controlling index.  When there is one,
`FOUND()` is true; when there is none, the pointer is past the end,
`EOF()` true and `FOUND()` false.  The value must be of the key's
type.  `FIND` is the same with a literal: the text after it, quotes
taken off when it has them, or a number for a numeric key; a macro
(`FIND &name`) gives it from a variable.

```{.xbase .run}
DO mkstaff
INDEX ON name TO byname
SEEK "Dot"
? FOUND(), RECNO(), name
FIND Eve
? FOUND(), RECNO()
FIND "Brian"
? FOUND(), RECNO()
SEEK "Zed"
? FOUND(), RECNO(), EOF()
INDEX ON age TO byage
SEEK 41
? FOUND(), name
FIND 29
? FOUND(), name
INDEX ON hired TO byhired
SEEK CTOD("07/20/84")
? FOUND(), name
```

```{.output}
.T.          4 Dot       
.T.          5
.T.          2
.F.          6 .T.
.T. Dot       
.T. Eve       
.T. Cy        
```

A character value shorter than the key finds the first key it begins,
with `SET EXACT OFF`.  Under the interpreter `SET EXACT ON` makes it
find only a key that is the value, blanks after it aside, as dBASE III
does; compiled, `SET EXACT` is no matter to `SEEK`, as the Clipper
guide says:

```{.xbase .run}
DO mkstaff
INDEX ON name TO byname
SEEK "Br"
? FOUND(), name
SET EXACT ON
SEEK "Br"
? FOUND()
SEEK "Brian"
? FOUND()
```

```{.output .interp}
.T. Brian     
.F.
.T.
```

```{.output .compiled}
.T. Brian     
.T.
.T.
```

`SEEK` passes over the records that `SET DELETED ON` and `SET FILTER`
hide, as `SKIP` does: when the first record with the key is hidden it
goes on to the next it may show, and finds it only if that record
has the key too.

```{.xbase .run}
DO mkstaff
APPEND BLANK
REPLACE name WITH "Cy", dept WITH "ZOO"
INDEX ON name TO byname
SET FILTER TO dept <> "SALES"
SEEK "Cy"
? FOUND(), RECNO(), dept
SEEK "Ada"
? FOUND(), EOF()
```

```{.output}
.T.          6 ZOO  
.F. .T.
```

A compiled program has `SET SOFTSEEK`, Clipper's: under `SET SOFTSEEK
ON` a `SEEK` that finds nothing goes to the record with the next key
after the value, `EOF()` false unless there is none, and `FOUND()`
false.  `DBSEEK(value, [soft])` is `SEEK` as a function, its value
`FOUND()`'s; `soft` is `SET SOFTSEEK` for this search alone.

```{.xbase .run .compiled}
DO mkstaff
INDEX ON name TO byname
? DBSEEK("Ca", .T.), RECNO(), name
? DBSEEK("Ca"), RECNO(), EOF()
```

```{.output}
.F.          3 Cy        
.F.          6 .T.
```

With no index open, `SEEK` and `FIND` are the error "Database is not
indexed" (dBASE III's 26; compiled, `DBFNTX/1020`, "Work area not
indexed"), and so is a value of the wrong type under the interpreter
("Data type mismatch").

## UNIQUE {#unique}

An index made with `SET UNIQUE ON`, or with `UNIQUE` after its name,
holds one record for each key, the first; the others are not in it, so
that a walk under it shows one record for each key.  A record added or
changed later whose key the index already has is left out of it, with
no error, and one whose key leaves the index takes no other record's
place.  `REINDEX` makes it again from the records as they are.

```{.xbase .run}
DO mkstaff
INDEX ON dept TO bydept UNIQUE
LIST dept, name
APPEND BLANK
REPLACE dept WITH "DEV", name WITH "Zed"
LIST dept, name
```

```{.output .interp}
Record#  dept  name
      2  ADMIN Brian     
      5  DEV   Eve       
      1  SALES Ada       

Record#  dept  name
      2  ADMIN Brian     
      5  DEV   Eve       
      1  SALES Ada       
```

```{.output .compiled}
      2  ADMIN Brian      
      5  DEV   Eve        
      1  SALES Ada        
      2  ADMIN Brian      
      5  DEV   Eve        
      1  SALES Ada        
```

Under the interpreter, `GO` to a record the controlling index does
not hold is dBASE III's error "Record is not in index" (20), and the
pointer goes past the end.  Compiled, `GO` goes there, as Clipper's
does; a walk from that record shows it first, then goes on from its
key's place in the index.

## SORT {#sort}

`SORT ON field [/A] [/D] [/C], ... TO name` writes the records to a
new table, `name.DBF`, in the order of the fields: `/A` ascending (the
default), `/D` descending, `/C` with case not minded, and `/DC` both.
It takes a scope, `FOR` and `WHILE` as chapter 9 says, `ALL` unless
given, and walks the controlling index when there is one.  Records of
equal keys keep the order they came in.

```{.xbase .run}
DO mkstaff
SORT ON dept, age /D TO bydept
USE bydept
LIST dept, name, age
USE staff
SORT ON hired TO byhired FOR age > 30
USE byhired
LIST name, hired
```

```{.output .interp}
Record#  dept  name       age
      1  ADMIN Dot         41
      2  ADMIN Brian        7
      3  DEV   Eve         29
      4  SALES Cy          52
      5  SALES Ada         36

Record#  name       hired
      1  Dot        09/15/83
      2  Cy         07/20/84
      3  Ada        03/12/85
```

```{.output .compiled}
      1  ADMIN Dot         41 
      2  ADMIN Brian        7 
      3  DEV   Eve         29 
      4  SALES Cy          52 
      5  SALES Ada         36 
      1  Dot        09/15/83 
      2  Cy         07/20/84 
      3  Ada        03/12/85 
```

A date sorts by date, a blank one first; numbers by value.  dBASE III
refuses to sort on a logical field; here false comes before true.
