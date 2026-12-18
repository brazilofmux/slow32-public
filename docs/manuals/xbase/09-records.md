# Records

Most of the commands that work on a table work on a set of its
records: which records, a scope says, and which of them, a condition.
This chapter covers scopes, `FOR` and `WHILE`, the records a walk
passes over, `LIST` and `DISPLAY`, finding a record with `LOCATE`, and
counting and summing.  Finding a record by its key, with an index, is
chapter 10's.

The examples use this table of eight people, made by a program of its
own that each example runs first:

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

## Scopes {#scopes}

A scope is one of four:

| Scope | The records |
|------------|-------------------------------------------------------------|
| `ALL` | every record, from the first |
| `NEXT n` | `n` records, from the current one |
| `RECORD n` | record `n` alone |
| `REST` | from the current record to the end |

A command without one has its own: `LIST`, `COUNT`, `SUM`, `AVERAGE`,
`LOCATE`, `COPY TO` and the rest that work on a table as a whole take
`ALL`; `DISPLAY`, `REPLACE`, `DELETE` and `RECALL`, the current record
alone.  A `FOR` condition makes the scope `ALL` unless one is given.

A walk leaves the pointer where it ended: past the end after `ALL` and
`REST`, and on the last record it came to after `NEXT`.

```{.xbase .run}
DO mkstaff
GO 3
LIST NEXT 3 name
? RECNO(), EOF()
LIST REST name
? RECNO(), EOF()
LIST RECORD 2 name
```

```{.output .interp}
Record#  name
      3  Cy        
      4  Dot       
      5  Eve       

         5 .F.
Record#  name
      5  Eve       
      6  Fay       
      7  Gus       
      8  Hal       

         9 .T.
Record#  name
      2  Brian     
```

```{.output .compiled}
      3  Cy         
      4  Dot        
      5  Eve        
         5 .F.
      5  Eve        
      6  Fay        
      7  Gus        
      8  Hal        
         9 .T.
      2  Brian      
```

## FOR and WHILE {#conditions}

`FOR condition` takes, of the records in the scope, those for which
the condition is true.  `WHILE condition` stops the walk at the first
record for which it is false, leaving the pointer there; a `WHILE`
without a scope begins at the current record, not the first.  Both may
be given, and `WHILE` is asked of every record the walk comes to,
whether `FOR` takes it or not:

```{.xbase .run}
DO mkstaff
LIST name FOR dept = "DEV"
GO TOP
LIST name, dept WHILE dept = "SALES"
? RECNO()
GO 3
LIST NEXT 4 name, age FOR age > 40 WHILE age > 30
? RECNO()
```

```{.output .interp}
Record#  name
      5  Eve       
      6  Fay       
      8  Hal       

Record#  name       dept
      1  Ada        SALES

         2
Record#  name        age
      3  Cy           52
      4  Dot          41

         5
```

```{.output .compiled}
      5  Eve        
      6  Fay        
      8  Hal        
      1  Ada        SALES 
         2
      3  Cy          52 
      4  Dot         41 
         5
```

## The records a walk passes over {#passed-over}

Under `SET DELETED ON` the deleted records are passed over, and under
`SET FILTER TO condition` the records for which it is false, by `SKIP`,
`GO TOP` and `GO BOTTOM`, and by every walk.  `NEXT n` counts the
records it comes to, not those it passes over.  `GO n` goes to record
`n` whatever it is, and `NEXT`, `REST` and `RECORD` begin at the
record the pointer is on, taken as it stands, in both dialects:

```{.xbase .run}
DO mkstaff
GO 3
DELETE
SET DELETED ON
GO TOP
LIST NEXT 3 name
GO 3
LIST NEXT 2 name
SET DELETED OFF
SET FILTER TO dept = "DEV"
COUNT TO n
? n, RECCOUNT()
GO 2
LIST NEXT 2 name
```

```{.output .interp}
Record#  name
      1  Ada       
      2  Brian     
      4  Dot       

Record#  name
      3 *Cy        
      4  Dot       

         3          8
Record#  name
      2  Brian     
      5  Eve       
```

```{.output .compiled}
      1  Ada        
      2  Brian      
      4  Dot        
      3 *Cy         
      4  Dot        
         3          8
      2  Brian      
      5  Eve        
```

`RECCOUNT()` is the records in the file, whatever hides them.  An
index (chapter 10) changes the order of the walk, not the records in
it: `NEXT` under an index takes the next records in the index's order,
from the current one.

## LIST and DISPLAY {#list}

`LIST` shows records, a line each, and `DISPLAY` the same with the
current record as its scope.  Each takes a list of expressions, its
columns; without one, every field.  Each line begins with the record's
number, and a deleted record has `*` after it; `OFF` leaves the number
out.  The scope and `OFF` may come before the expression list or
after it; the conditions come after it.

Under the interpreter the lines are dBASE III's.  A heading line
names the columns, with the expressions as they were written.  Each
column is as wide as its first value or its heading, whichever is
wider; numbers are right-aligned, and so are their headings.  A heading is the
expression as it was typed, the blanks before a clause after it
counted, and so a column can be wider than it looks, as in dBASE III:

```{.xbase .run .interp}
DO mkstaff
LIST name, age NEXT 2
LIST name, age, age * 1.5 FOR age > 50
LIST OFF name, dept FOR age > 50
```

```{.output}
Record#  name        age
      1  Ada          36
      2  Brian         7

Record#  name       age  age * 1.5
      3  Cy          52       78.0
      8  Hal         61       91.5

 name       dept
 Cy         SALES
 Hal        DEV  
```

Compiled, the lines are Clipper's: no heading, the record number in
seven columns, each value after a blank in its own width.  Clipper's
`LIST` with no expressions shows the record numbers alone:

```{.xbase .run .compiled}
DO mkstaff
LIST name, age, age * 1.5 FOR age > 50
LIST OFF name, dept FOR age > 50
```

```{.output}
      3  Cy          52         78.0 
      8  Hal         61         91.5 
 Cy         SALES 
 Hal        DEV   
```

A memo field named in the list shows its text (chapter 8).  Under the
interpreter, `DISPLAY` with a scope of more than one record stops
after each screenful and waits for a key, as dBASE III does; `LIST`
does not.  `TO PRINT` sends the lines to the printer as well, and
`TO FILE name` to a file (chapter 14).

## LOCATE and CONTINUE {#locate}

`LOCATE FOR condition` goes to the first record in its scope (`ALL`
unless given) for which the condition is true, and `FOUND()` says
whether there was one; when there is none the pointer is where the
walk ended, past the end for `ALL`.  `CONTINUE` goes on to the next,
with the same scope and conditions.  Each work area has its own
`LOCATE` and `FOUND()`.

```{.xbase .run}
DO mkstaff
LOCATE FOR dept = "DEV"
DO WHILE FOUND()
   ? RECNO(), name
   CONTINUE
ENDDO
? RECNO(), EOF()
GO 2
LOCATE NEXT 2 FOR age > 50
? FOUND(), RECNO()
```

```{.output}
         5 Eve       
         6 Fay       
         8 Hal       
         9 .T.
.T.          3
```

`LOCATE` reads the records one by one; on a long table an index and
`SEEK` (chapter 10) go to a record by its key at once.

## Counting and summing {#counting}

`COUNT` counts the records in its scope that its conditions take;
`SUM` adds up expressions over them, and `AVERAGE` gives their means.
Each takes `ALL` unless a scope is given, and leaves the pointer where
the walk ended.  `TO` names the variables for the results, one for
each expression:

```{.xbase .run}
DO mkstaff
COUNT FOR dept = "DEV" TO n
SUM salary, age FOR age > 30 TO total, ages
AVERAGE salary TO mean
? n, total, ages, mean
? RECNO(), EOF()
```

```{.output}
         3       8631.50        268       1441.44
         9 .T.
```

`SUM` without expressions sums every numeric field.  A total has the
decimals of the expression summed.  An average has them too under
the interpreter, as in dBASE III; compiled, it has `SET DECIMALS`'
(2 unless set), as in Clipper.  An `AVERAGE` of no records is 0.

Under the interpreter with `SET TALK ON`, as at the dot prompt, the
three say what they did, as dBASE III says it: how many records,
then a heading and a line of results.  Each column is as wide as its
expression's value or its text as typed, the wider, and three wider
for `SUM`; with no records, "No records", and zeros:

```{.xbase .run .interp}
DO mkstaff
SET TALK ON
COUNT FOR age > 40
SUM salary, age FOR age > 30
AVERAGE salary, age FOR dept = "SALES"
SUM salary FOR .F.
SET TALK OFF
```

```{.output}
      4 records 
      6 records summed
     salary     age
    8631.50     268
      3 records averaged
  salary  age
 1226.83   44
No records summed
     salary
       0.00
```
