# Reports, labels and the printer

A program prints in three ways: line by line through the console, as
`?` writes, which the printer and a file can share with the screen; at
a place on the page, as `@ ... SAY` writes, with `SET DEVICE TO PRINT`;
and from a form, a file that describes a report (`REPORT FORM`) or a
sheet of mailing labels (`LABEL FORM`), made by `CREATE REPORT` and
`CREATE LABEL`.  The forms are dBASE III's files, `.FRM` and `.LBL`,
which Clipper reads too, so a form made by either runs in both.

The interpreter prints a report as dBASE III PLUS prints it, each
report and sheet of labels held to dBASE's own output byte for byte
(`test_dbase3_reports` in `xbase/tests`), and a compiled program prints
one as CA-Clipper 5.2 does, by the rules of CA's `FRMRUN.PRG` and
`LBLRUN.PRG`.  The two layouts differ in small ways, which the
examples show.

The examples below use the table `staff` of [chapter 9](09-records.md)
again: each runs this first.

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

## Where output goes {#streams}

The console is the stream `?`, `??`, `LIST`, `DISPLAY`, `TEXT` and a
report write to.  It goes to the screen unless `SET CONSOLE OFF`; to
the printer as well under `SET PRINT ON`; and to the alternate file
as well under `SET ALTERNATE ON`.

| Command | What it does |
|------------------------|------------------------------------------------|
| `SET PRINT ON` / `OFF` | the console goes to the printer too, or stops |
| `SET PRINTER TO name` | the printer is the file `name` (`.prn` added) |
| `SET PRINTER TO` | the printer is the printer again; the file is closed |
| `SET ALTERNATE TO name` | the alternate file is `name` (`.txt` added), made afresh |
| `SET ALTERNATE ON` / `OFF` | the console goes to that file too, or stops |
| `CLOSE ALTERNATE` | the alternate file is closed |
| `SET DEVICE TO PRINT` | `@ ... SAY` writes on the printer, not the screen |
| `SET DEVICE TO SCREEN` | `@ ... SAY` writes on the screen again |
| `EJECT` | a new page on the printer |

The printer is a file: `SET PRINTER TO`'s, or else `PRN.TXT` in the
current directory (the file the variable `XBASE_PRN` names, under the
interpreter), made afresh the first time anything is printed.  What
goes to it is what dBASE III sends a printer: each line ended by a
carriage return and a line feed, and a new page a carriage return and
a form feed.  The alternate file has the console's lines as the screen
has them, ended by a line feed alone (chapter 1).

A command that lists -- `LIST`, `DISPLAY`, `REPORT FORM`, `LABEL FORM`
-- takes `TO PRINT` to send its lines to the printer as well, and the
report and label commands take `TO FILE name` to write them to a file
(`.txt` added).  Both show the report on the screen too, as dBASE III
and Clipper do, unless the command says `NOCONSOLE` (Clipper's; the
interpreter takes it too) or `SET CONSOLE OFF` is in force.  Under
`SET SAFETY ON` the interpreter asks before `TO FILE` writes over a
file, as dBASE III does ([chapter 16](16-settings.md)).

## REPORT FORM {#report}

```
REPORT FORM name [scope] [FOR condition] [WHILE condition]
   [HEADING text] [PLAIN] [SUMMARY] [NOEJECT]
   [TO PRINT | TO FILE name] [NOCONSOLE]
```

prints the records of the current table through the form `name`
(`.frm` added).  The scope is `ALL` unless given ([chapter
9](09-records.md#scopes)); the records are those the index orders and
`SET FILTER` and `SET DELETED` let through.  `HEADING` is a
character expression, printed at the top of each page beside the page
number (a `;` in it starts a new line); `PLAIN` leaves out the page
numbers and the date and prints the headings on the first page alone;
`SUMMARY` prints the totals without the records; `NOEJECT` leaves out
the new page before the report.

### The form: CREATE REPORT {#create-report}

`CREATE REPORT name` makes a form by asking for it, a question a line:

| Question | The answer |
|------------------------|------------------------------------------------|
| `Page title?` | the title, a `;` between its lines |
| `Page width (80)?` | the page's width, in characters |
| `Left margin (8)?` | the columns left before each line |
| `Right margin (0)?` | the columns left at the right |
| `Lines per page (58)?` | the lines a page holds |
| `Double space report? (Y/N)` | a blank line after each record |
| `Group on expression?` | an expression whose change starts a group |
| `Group heading?` | the text before each group's value |
| `Sub-group on expression?` | the same, within each group |
| `Sub-group heading?` | its heading |
| `Summary report only? (Y/N)` | as `SUMMARY` |
| `Page eject after report? (Y/N)` | a new page at the end |

then, for each column, its contents (an expression), its heading (a `;`
between its lines), its width, and for a number its decimal places and
whether it is totalled; an empty contents ends the columns.  An empty
answer takes the value in brackets, or none.  The group and sub-group
headings are asked only for an expression.  This is a line at a time,
where dBASE III's `CREATE REPORT` is a screen of menus, and its form is
the same file.  `MODIFY REPORT` and `MODIFY LABEL` are not here: a form
is made again.  A compiled program reads a form; Clipper has no
`CREATE REPORT`, and the compiler's is the interpreter's.

The form below is the one the examples use: a title, the department as
its group, and three columns, the salaries totalled.

```{.file name="staff.frm" table="mkstaff"}
Staff
60
2
0
58
N
dept
Department

N
N
name
Name
10
age
Age
3
0
N
salary
Salary
9
2
Y

```

### The layout {#report-layout}

```{.xbase .run env="S32_CLOCK=step S32_CLOCK_EPOCH=542721600"}
DO mkstaff
INDEX ON dept TO sdept
REPORT FORM staff
```

```{.output .interp}
  Page No.     1
  03/14/87
                            Staff

  Name      Age    Salary


 ** Department ADMIN
  Brian       7    900.00
  Dot        41   1100.25
 ** Subtotal **
                 2000.25

 ** Department DEV  
  Eve        29   2000.00
  Fay        33   1750.75
  Hal        61   2100.00
 ** Subtotal **
                 5850.75

 ** Department SALES
  Ada        36   1200.50
  Cy         52   1500.00
  Gus        45    980.00
 ** Subtotal **
                 3680.50
 *** Total ***
                11531.50
```

```{.output .compiled}
  Page No.     1
  03/14/87
                            Staff
  
  Name       Age    Salary
  
  
  
  ** Department ADMIN
  Brian        7    900.00
  Dot         41   1100.25
  ** Subtotal **
                   2000.25
  
  ** Department DEV  
  Eve         29   2000.00
  Fay         33   1750.75
  Hal         61   2100.00
  ** Subtotal **
                   5850.75
  
  ** Department SALES
  Ada         36   1200.50
  Cy          52   1500.00
  Gus         45    980.00
  ** Subtotal **
                   3680.50
  *** Total ***
                  11531.50
```

A page begins with its number and the date, then the title centred on
the page, then the column headings, a numeric column's to the right;
a group begins with its heading and value, and ends with its subtotals;
the totals end the report.  The dialects part in the details: dBASE
III starts the group lines a column into the margin and puts no blank
between two columns, where Clipper's lines start at the margin, with a
blank between columns, and its empty lines carry the margin.  A value
wider than its column is wrapped onto more lines, a character value at
its blanks; a number too wide loses its decimals, rounded, then is
shown as asterisks.  When a page is full, the report goes on on a new
one under the same headings; `SUMMARY` prints the group lines and their
totals alone.

```{.xbase .run env="S32_CLOCK=step S32_CLOCK_EPOCH=542721600"}
DO mkstaff
INDEX ON dept TO sdept
h = "All departments"
REPORT FORM staff SUMMARY HEADING h
```

```{.output .interp}
  Page No.     1      All departments
  03/14/87
                            Staff

  Name      Age    Salary


 ** Department ADMIN
 ** Subtotal **
                 2000.25

 ** Department DEV  
 ** Subtotal **
                 5850.75

 ** Department SALES
 ** Subtotal **
                 3680.50
 *** Total ***
                11531.50
```

```{.output .compiled}
  Page No.     1       All departments       
  03/14/87
                            Staff
  
  Name       Age    Salary
  
  
  
  ** Department ADMIN
  ** Subtotal **
                   2000.25
  
  ** Department DEV  
  ** Subtotal **
                   5850.75
  
  ** Department SALES
  ** Subtotal **
                   3680.50
  *** Total ***
                  11531.50
```

The second form, `pay.frm`, has a title of two lines, no group, and a
page of twelve lines.

```{.file name="pay.frm" table="mkstaff"}
Pay;by name
40
0
0
12
N


N
N
name
Name
10
salary
Salary
9
2
Y

```

`TO FILE` writes the report to a file, here without showing it.  A
new page is a form feed (shown below as `[FF]`): dBASE III writes one
before the report and one at each new page; Clipper writes none to a
file, only to the printer.

```{.xbase .run env="S32_CLOCK=step S32_CLOCK_EPOCH=542721600"}
DO mkstaff
REPORT FORM pay TO FILE pay NOCONSOLE
? STRTRAN(MEMOREAD("pay.txt"), CHR(12), "[FF]")
```

```{.output .interp}
[FF]
Page No.     1
03/14/87
                  Pay
                by name

Name         Salary


Ada         1200.50
Brian        900.00
Cy          1500.00
Dot         1100.25[FF]
Page No.     2
03/14/87
                  Pay
                by name

Name         Salary


Eve         2000.00
Fay         1750.75
Gus          980.00
Hal         2100.00[FF]
Page No.     3
03/14/87
                  Pay
                by name

Name         Salary


*** Total ***
           11531.50
```

```{.output .compiled}

Page No.     1
03/14/87
                  Pay
                by name

Name          Salary


Ada          1200.50
Brian         900.00
Cy           1500.00
Dot          1100.25
Page No.     2
03/14/87
                  Pay
                by name

Name          Salary


Eve          2000.00
Fay          1750.75
Gus           980.00
Hal          2100.00
Page No.     3
03/14/87
                  Pay
                by name

Name          Salary


*** Total ***
            11531.50
```

## LABEL FORM {#label}

```
LABEL FORM name [scope] [FOR condition] [WHILE condition] [SAMPLE]
   [TO PRINT | TO FILE name] [NOCONSOLE]
```

prints a label for each record, through the form `name` (`.lbl`
added), the labels side by side in bands.  The scope and the clauses
are `REPORT FORM`'s.  `SAMPLE` first prints a band of asterisks the
size of the labels, to line up the paper, and asks `Do you want more
samples? (Y/N)` until the answer is `N`.

`CREATE LABEL name` asks for the form:

| Question | The answer |
|------------------------|------------------------------------------------|
| `Label remark?` | a remark, kept in the form |
| `Label height (5)?` | the lines a label holds |
| `Label width (35)?` | its width |
| `Left margin (0)?` | the columns before the first label |
| `Lines between labels (1)?` | the blank lines after each band |
| `Spaces between labels (0)?` | the blanks between two labels |
| `Labels across (1)?` | the labels in a band |
| `Line 1 contents?` ... | an expression for each line of a label |

```{.file name="staff.lbl" table="mkstaff"}
Staff
3
16
0
1
2
3
name
dept
"Age " + LTRIM(STR(age))
```

Each line of a label is its expression's value, cut to the label's
width.  A line with no expression, or whose value is blank, is left
out and the label closes up: dBASE III then centres what is left
between blank lines, where Clipper puts the blank lines below.

```{.xbase .run}
DO mkstaff
LABEL FORM staff FOR age > 30
```

```{.output}
Ada               Cy                Dot
SALES             SALES             ADMIN
Age 36            Age 52            Age 41

Fay               Gus               Hal
DEV               SALES             DEV
Age 33            Age 45            Age 61
```

## The printer {#printer}

Under `SET PRINT ON` the console's lines go to the printer as well;
under `SET DEVICE TO PRINT`, what `@ ... SAY` writes goes to the
printer and not to the screen.  `PROW()` and `PCOL()` say where on the
page the printer is, counted from 0 as `ROW()` and `COL()` are.  An
`@ ... SAY` lower on the page moves the printer down to its row with
new lines, and across to its column with blanks; one to the left on
the same row returns the carriage and moves across again, printing over
what is there; one higher on the page starts a new page.  `EJECT`
starts a new page and puts `PROW()` and `PCOL()` back to 0; `SET MARGIN
TO n` puts `n` blanks before each line printed.

```{.xbase .run}
SET PRINTER TO out
SET PRINT ON
? "one"
?? "two"
? PROW(), PCOL()
SET PRINT OFF
SET DEVICE TO PRINT
@ 3, 4 SAY "row 3"
@ 3, 20 SAY "on along"
@ 1, 0 SAY "back up: a new page"
SET DEVICE TO SCREEN
EJECT
SET PRINTER TO
? STRTRAN(STRTRAN(MEMOREAD("out.prn"), CHR(13), ""), CHR(12), "[FF]")
```

```{.output .interp}
onetwo
   2    4

onetwo
   2    4
    row 3           on along[FF]
back up: a new page[FF]
```

```{.output .compiled}
onetwo
         1          6

onetwo
         1          6
    row 3           on along[FF]
back up: a new page[FF]
```

The `?` line shows that the dialects evaluate it differently ([chapter
13](13-screen.md#console)): dBASE III starts the new line, then asks
`PROW()`, which is 2; Clipper asks first.

## SET ALTERNATE {#alternate}

`SET ALTERNATE TO name` makes the file `name` (`.txt` added) and, with
`SET ALTERNATE ON`, the console's lines go to it as they go to the
screen: a record of what a program said.  `SET ALTERNATE OFF` stops
them and `ON` starts them again; `CLOSE ALTERNATE`, or `SET ALTERNATE
TO` with no name, closes the file.  What `@ ... SAY` writes is not
console output, and does not go to it.

## TEXT ... ENDTEXT {#text}

```
TEXT
lines
ENDTEXT
```

writes the lines between as they stand, each on a new line as `?`
writes it, to the console: the screen, the printer under `SET PRINT
ON`, and the alternate file.  Nothing in them is evaluated.

```{.xbase .run}
SET ALTERNATE TO notes
SET ALTERNATE ON
TEXT
  Dear reader,
the text, as it stands: 1 + 1, &name
ENDTEXT
SET ALTERNATE OFF
? "not in the file"
CLOSE ALTERNATE
? MEMOREAD("notes.txt")
```

```{.output}
  Dear reader,
the text, as it stands: 1 + 1, &name
not in the file

  Dear reader,
the text, as it stands: 1 + 1, &name
```

## Where the dialects and dBASE III part {#differences}

- `CREATE REPORT` and `CREATE LABEL` ask a line at a time, where dBASE
  III's are screens of menus; the forms they write are the same.
  `MODIFY REPORT` and `MODIFY LABEL` are not here.
- dBASE III shows a form feed on the screen as a character, `♀`; the
  interpreter writes nothing there.  To the printer, to a file and to
  the alternate file it writes the form feed, as dBASE does.
- dBASE III ends each band of labels with a carriage return alone,
  which moves nothing; it is left out.
- A label line whose value is logical is an error in dBASE III; here
  it prints `.T.` or `.F.`.
- The files written -- `TO FILE` and the alternate file -- end each
  line with a line feed, not dBASE's carriage return and line feed,
  and have no Ctrl-Z at the end (chapter 1).  The printer has dBASE's
  carriage returns.
