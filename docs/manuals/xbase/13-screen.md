# The screen

A program writes to the screen in two ways: line by line through the
console, as `?` writes, and at a place, as `@ ... SAY` writes.  It reads
the keyboard in three: a line or a key at a time through the console
(`ACCEPT`, `INPUT`, `WAIT`), a key at a time (`INKEY()`), and a screen
of fields at a time (`@ ... GET` and `READ`, and `EDIT` and `BROWSE`,
which are made of them).  The screen is the terminal's, 25 rows of 80
columns, the rows numbered from 0 at the top and the columns from 0 at
the left, as in dBASE III and Clipper; `MAXROW()` and `MAXCOL()` are 24
and 79.

The interpreter's screen is dBASE III PLUS's: its layouts, its keys and
its messages were each held to dBASE III's own, the screen it leaves
after the same program and the same keys compared row by row (the
screen tests in `xbase/tests/screen`).  A compiled program's is
Clipper's, from the guide and CA's `GETSYS.PRG`.  Where they part, this
chapter says how.

The examples below that show a screen ran with a terminal, the keys
in their input block typed; the screen is shown from its top row down
to its last with anything on it.  Without a terminal -- output sent to
a file or a pipe -- a program still runs: `@ ... SAY` writes its text
at the end of the output, and `READ` reads each `GET`'s answer as a
line.

## The console: ? and ?? {#console}

`?` starts a new line and writes its expressions on it, a space
between each two; `??` writes them where the last output ended.  Each
value is shown as [chapter 5](05-expressions.md#numbers) says.  The
console is the screen, the alternate file when `SET ALTERNATE` is on,
and the printer under `SET PRINT ON` ([chapter 14](14-reports.md)); `SET
CONSOLE OFF` takes the screen out of it.  What the console writes moves
the cursor, so `ROW()` and `COL()` follow it, and `@ ... SAY` and `?`
come out in the order the program ran them.  At the bottom row a new
line moves the screen up a row.

The dialects evaluate a `?` line differently.  dBASE III starts the
new line, then evaluates each expression and writes it before the
next is evaluated.  A compiled `?` is Clipper's `QOUT()`, its
arguments evaluated before it writes:

```{.xbase .run .screen}
CLEAR
? COL(), COL(), ROW()
```

```{.output .screen .interp}

  0   3   1
```

```{.output .screen .compiled}

         0          0          0
```

## @ ... SAY {#say}

`@ row, col SAY expression [PICTURE picture]` writes the value at that
place, through the picture if there is one (the pictures are
[chapter 12's](12-functions.md#pictures)), and leaves the cursor after
it.  A logical is `T` or `F`.

`@ row, col` alone clears the row from that column to its end.  `@ r1,
c1 CLEAR TO r2, c2` clears the rectangle, and `@ r1, c1 CLEAR` the
rectangle to the bottom right corner.  `@ r1, c1 TO r2, c2` draws a box
in single lines, or with `DOUBLE` double ones; a box one row high, or
one column wide, is a line.  `CLEAR` clears the whole screen and puts
the cursor at its top left corner (and releases the `GET`s, as `CLEAR
GETS` does).

```{.xbase .run .screen}
CLEAR
@ 1,1 TO 4,10
@ 1,12 TO 4,20 DOUBLE
@ 2,3 SAY "box"
@ 6,0 SAY REPLICATE("x", 20)
@ 6,5 CLEAR TO 6,9
@ 7,0 SAY 1234.5 PICTURE "9,999.99"
@ 7,10 SAY 3 > 2
```

```{.output .screen}

 ┌────────┐ ╔═══════╗
 │ box    │ ║       ║
 │        │ ║       ║
 └────────┘ ╚═══════╝

xxxxx     xxxxxxxxxx
1,234.50  T
```

`ROW()` and `COL()` are where the cursor is; `SETPOS(row, col)` and
`DEVPOS(row, col)` put it there, and `DEVOUT(value)`, `DISPOUT(value)`
and `DEVOUTPICT(value, picture)` write a value where it stands, as `@
... SAY` would.  `QOUT()` and `QQOUT()` are `?` and `??` as functions.

## @ ... GET and READ {#get}

`@ row, col GET name` puts a field on the screen for a variable or a
field of the current record, showing its value; `READ` then lets the
user edit them, one after the other, and stores each value that was
changed.  `@ row, col SAY expression GET name` is a `SAY` and a `GET`
on one line, the field a column after the text.

```
@ row, col [SAY expression] GET name [PICTURE picture]
    [RANGE low, high] [VALID condition] [WHEN condition]
```

The `GET` shows the value as it will be edited.  A string is as wide
as itself; a number is shown through its picture, or ten columns wide
without one (a field's number through its field's width and
decimals: a blank `N(5,1)` field shows `   . `); a date as `SET DATE`
shows it; a logical as one column, `T` or `F` (`Y` or `N` under a
picture of `Y`).  `SET DELIMITERS ON` puts a colon (or the characters
`SET DELIMITERS TO` gives) either side of each field.

The picture's functions and template are those of `TRANSFORM()`
([chapter 12](12-functions.md#pictures)), with what they mean to typing:
`!` makes a letter a capital, `9` and `#` take digits (and a sign),
`A` takes letters, `L` and `Y` a logical's letters; `@K` clears the
field at the first key typed, and `@S` with a number makes the field a
window that many columns wide onto a longer string, moving as the
cursor does.

```{.xbase .run .screen}
CLEAR
name = "ann      "
age = 30
ok = .F.
@ 1,0 SAY "Name" GET name PICTURE "@!"
@ 2,0 SAY "Age " GET age PICTURE "999"
@ 3,0 SAY "OK  " GET ok
READ
@ 5,0 SAY name + STR(age, 4)
@ 5,20 SAY ok
```

```{.input}
bob
42
y
```

```{.output .screen}

Name BOB
Age   42
OK   Y

BOB        42       T
```

### The keys

| Key | In a `READ` |
|------------------|------------------------------------------------|
| a character | typed over the one at the cursor (inserted under `Ins`); past the field's end, the next field (with `SET CONFIRM ON`, not until Enter) |
| Enter | the next field; after the last, the `READ` ends |
| Left, Right | a character, a template's fixed characters passed over |
| Home, End | the field's start, and its end |
| Up, Down | the field before, and after |
| Backspace, Del | the character before the cursor, or at it, taken out |
| Ctrl-Y | the field cleared from the cursor |
| Ctrl-U | the field as it was |
| Ins | insert or overtype |
| `.` in a number | what is typed before it is the whole number, the cursor to the decimals |
| PgUp, PgDn, Ctrl-End (Ctrl-W) | the `READ` ends, every field kept |
| Esc | the `READ` ends; the field being edited is not stored |

A number's field is cleared by the first key typed in it, its old
digits still shown until typed over, as dBASE III shows them.

The dialects part at the ends.  In dBASE III, Up from the first field
or Down from the last ends the `READ`, and so do Left before the first
field's first character and Right past the last's last; Left and Right
past a field's ends go on to the field before or after, and Up and Down
keep the cursor's place in the field.  In a compiled program, as
GETSYS, the cursor stays in the first and the last fields unless
`READEXIT(.T.)` has been called, and goes to a field's start.

### What READ leaves

`READKEY()` says how the last `READ` ended, by dBASE III's codes: 0
Left before the first field, 1 Right past the last, 4 Up, 5 Down, 6
PgUp, 7 PgDn, 12 Esc, 14 Ctrl-End, 15 Enter after the last field or a
character typed past its end; 256 more when any field was changed
(not for Esc under the interpreter, where it is 12 either way).
`UPDATED()` is true when a field was changed; `LASTKEY()` is the code
of the last key read ([below](#keys)).  A compiled `READKEY()` is CA's
`READKEY.PRG`, with the same codes.

`RANGE` refuses a value outside the two.  Under the interpreter
dBASE III's message is on row 0 from column 39, "RANGE is 1 to 120
(press SPACE)", and only the space bar goes on; a date that is no date
is "Invalid date. (press SPACE)" there.  Compiled, the message is
Clipper's on the scoreboard (row 0, from column 60) with `SET
SCOREBOARD ON`.  Either way the field is edited again.  `VALID` and
`WHEN` are Clipper's: the condition is tested as the cursor leaves the
field, or comes to it, and a field whose `VALID` is false is edited
again; the interpreter takes them as well.

The `GET`s stay until `CLEAR GETS`, `CLEAR`, or the end of the `READ`
(`READ SAVE` keeps them).  A `GET` reads its variable when the cursor
comes to it, so a field the `READ` comes back to shows what was stored.
A `READ` with no `GET`s waits for a key under the interpreter, as
dBASE III's does, and returns at once compiled.

### Formats {#format}

`SET FORMAT TO name` makes a format of the file `NAME.FMT`, `@`
commands and other statements, and `READ` uses it.  Under the
interpreter, as in dBASE III, `READ` clears the screen and runs the
format a page at a time, a `READ` line in it ending a page; PgDn (or
leaving a page's last field) goes on to the next page and PgUp back,
and the format stays with the work area until `CLOSE FORMAT`, `SET
FORMAT TO` with no name, or the table is closed.  `EDIT` uses it too.
In a compiled program the format is compiled in -- `s32xbc` reads
`NAME.FMT` as it reads a `DO`'s program -- and is a procedure `READ`
calls before it starts, with no clearing of the screen, as Clipper's
compiler makes of it.

```{.file name="card.fmt"}
@ 1,0 SAY "Name" GET name
@ 2,0 SAY "Age " GET age
```

```{.xbase .run .screen}
CLEAR
@ 10,0 SAY "before"
name = "ann      "
age = 30
SET FORMAT TO card
READ
@ 4,0 SAY name + STR(age, 4)
```

```{.input}
bob
42
```

```{.output .screen .interp}

Name bob
Age          42

bob        42
```

```{.output .screen .compiled}

Name bob
Age          42

bob        42





before
```

## EDIT, APPEND, INSERT and BROWSE {#edit}

`EDIT [record]`, `APPEND`, `INSERT` and `BROWSE` edit the current
table at the screen.  All four are dBASE III's: their layouts and
their keys were held to its screens.  Each is a `READ` of the current
record's fields, with the keys of the table about it.

`EDIT` shows one record: "Record No." and its number on row 0 ("Del"
at column 42 if it is deleted), `SET MENU`'s box of keys on rows 1 to
6 (`SET MENU ON`, as it starts), then each field on a row of its own,
its name at column 0 and its value at column 12; a memo shows `memo`,
a stop the cursor comes to.  With a format open, the format alone.
PgDn, or leaving the last field, goes to the next record, and past the
last record `EDIT` ends at the end of the file; PgUp, or Up from the
first field, goes to the one before, and before the first `EDIT` ends.
Ctrl-U deletes the record, or recalls it.  Ctrl-End ends `EDIT`; Esc
ends it with the record as it was before it came to the screen, every
field.

`APPEND` is `EDIT` on a new record at the end of the table, numbered
one past the last.  The record is kept when it was changed, or when
Ctrl-End ends `APPEND` (changed or not, `READKEY()` 270); Esc takes it
back, and so does leaving it untouched.  Past a kept record's last
field another new record comes; Enter at the start of an untouched
one ends `APPEND`, `READKEY()` 16, and so do PgDn, or leaving its last
field, untouched (7 and 15).  Up or PgUp from an untouched new record
takes it back and goes to the record before, `EDIT`'s from there
until past the last record, where a new one comes again; from a
changed one they keep it and stay on it.  `APPEND` ends on the
table's last record.

`INSERT [BEFORE]` is the same on a record put after the current one,
or before it with `BEFORE`, the records after it moved up one: one
record, kept or taken back (the records after it moved down again) as
`APPEND` keeps one, and `INSERT` ends with it.  `INSERT BLANK
[BEFORE]` puts the record in without the screen ([chapter
8](08-tables.md#replace)).  With an index open the record goes at the
end, as `APPEND`'s does.

```{.xbase .run .screen}
DBCREATE("guests", {{"NAME", "C", 8, 0}, {"AGE", "N", 3, 0}})
USE guests
SET MENU OFF
APPEND
CLEAR
? RECCOUNT(), RECNO(), name, age
```

```{.input}
Zed
40
```

```{.output .screen}

         1          1 Zed       40
```

With `SET STATUS ON`, `EDIT`, `APPEND` and `INSERT` show `BROWSE`'s
status bar on row 22 (below) in place of the record number on row 0,
"EDIT", "APPEND" or "INSERT" its first word; a new record is not in
the count yet, `APPEND`'s shown as `EOF`.  They then leave the screen
as it is, the bar the command line's, "Command" -- which dBASE III
keeps up after every command, and which here stays as it was left.
`SET STATUS` is `OFF` as the programs start, as dBASE III's is with
the `CONFIG.DB` of the screens it was held to, and it does nothing
else: dBASE III's `?` scrolls above the bar when it is on, and here it
does not.

`BROWSE` shows a record to a row: the fields' names on the first row
(row 7 under `SET MENU`'s box, row 1 without it), each padded with
dashes to its column's width, then the records from the current one
down, to row 18; the status bar on row 22 -- `BROWSE`, the drive, the
table's alias, the record's number and the table's count, `Ins` and
`Del` -- and "View and edit fields." on row 24.  A column is as wide as
its field or its name, whichever is wider, a space between columns,
and as many as fit the 80 columns are shown:

```{.output .screen}
cursor 3 11
 1|NAME-- AG BORN---- OK NOTE PAY-----
 2|n1      1 01/01/86 F  memo     1.50
 3|n2      2 01/02/86 T  memo     3.00
 4|n3      3 01/03/86 F  memo     4.50
 5|n4      4 01/04/86 T  memo     6.00
22|BROWSE          ║<C:>║TYP                    ║Rec: 1/4           ║      ║
24|                             View and edit fields.
```

(the screen of `BRWKEYS` in `xbase/tests/screen`, its rows numbered; the
cursor's place is its row and column counted from 1.)

| Key | In `BROWSE` |
|------------------|------------------------------------------------|
| Up, Down | a record; at the page's top or bottom row the page moves a row |
| PgUp, PgDn | the page's rows less one, records and page together, stopping at the table's ends |
| Home, End | the field before, or after; past the row's first or last, the record before or after, the same field |
| Enter, Right past a field's end | the next field; after the last, the next record |
| Ctrl-Left, Ctrl-Right | the columns a field to the left or right, until the last field is in view |
| Ctrl-U | the record deleted, or recalled |
| Ins | insert or overtype, on the status bar |
| F1 | `SET MENU`'s box off, or on |
| Ctrl-Home | the options: Bottom, Top, Lock, Record No., Freeze |
| Ctrl-End | `BROWSE` ends |
| Esc | `BROWSE` ends; the current record as it was |

Down, or Enter past the last field, on the last record asks "===> Add
new records? (Y/N)" on row 23, and waits for one key.  Y makes a new
record's row under the last -- the status bar's record `EOF`, "Add new
records." on row 24 -- which is kept as `APPEND`'s is: changed, it is
kept by Down or by leaving its last field, which make another, by Up,
which goes on to the record above, or by Ctrl-End; untouched, Up,
Down, or leaving it takes it back, the last record current again; Esc
takes it back and ends `BROWSE`.  Any other answer leaves the cursor
where it was.

Ctrl-Home shows dBASE III's options on row 0, the time beside them;
Left and Right choose one, round from either end, Enter takes it and
Esc leaves them.  Bottom and Top go to the last record and the first,
Record No. to the one whose number is typed, each heading the page;
Lock and Freeze ask what `LOCK` and `FREEZE` would say (Freeze with no
name ends it).

```
BROWSE [FIELDS field, ...] [LOCK n] [FREEZE field] [WIDTH n]
    [NOFOLLOW] [NOMENU] [NOAPPEND]
```

`FIELDS` names the columns, in order; `LOCK n` keeps the first `n` at
the left when the columns move; `FREEZE` edits that one field alone,
Home and End then going a record; `WIDTH n` shows a string at most `n`
columns wide, a window that moves as the cursor does.  `NOAPPEND`
takes away the question past the last record; `NOFOLLOW` and `NOMENU`
are taken and change nothing here.  `BROWSE` of a table with no
records to show returns at once.  It leaves the record it ended on
current, clears the screen, and gives `READKEY()` 256 more when
anything was changed in it, not only in its last `READ`.

`SET MENU`'s box, and the lines that tell the keys, show dBASE III's
arrows as `^ v < >` and its Enter as `<─┘`, the characters it draws
them with being the terminal's control codes.  Clipper's `BROWSE()`
and `DBEDIT()`, functions, are [below](#objects).

## ACCEPT, INPUT and WAIT {#input}

```
ACCEPT [prompt] TO name
INPUT [prompt] TO name
WAIT [prompt] [TO name]
```

Each starts a new line and shows its prompt, an expression of any type.
`ACCEPT` takes a line of text and stores it as a string; `INPUT` takes
an expression, evaluates it and stores its value (`"hi"` typed is a
string, `12.5` a number); `WAIT` takes one key, "Press any key to
continue..." its prompt when it has none, and stores it as a string of
one character -- the null string for Enter or a key that is not a
character.  At the terminal the line is shown as it is typed and
Backspace takes a character back; `INPUT` asks again, on the next line,
when the answer is blank, and when it does not evaluate, saying why.

```{.xbase .run}
ACCEPT "Name? " TO name
INPUT "Age? " TO age
WAIT "More? " TO more
? name, age + 1, more
```

```{.input}
Ann
41
y
```

```{.output .interp}
Name? 
Age? 
More? 
Ann          42 y
```

```{.output .compiled}
Name? 
Age? 
More? 
Ann         42 y
```

## Keys {#keys}

Every key is a number: a character its code, and the others Clipper's
`INKEY()` codes, which the interpreter uses too.

| Key | Code | Key | Code |
|------------|------|------------|------|
| Enter | 13 | Esc | 27 |
| Up | 5 | Down | 24 |
| Left | 19 | Right | 4 |
| Home | 1 | End | 6 |
| PgUp | 18 | PgDn | 3 |
| Ins | 22 | Del | 7 |
| Backspace | 8 | Tab | 9 |
| Ctrl-Home | 29 | Ctrl-End | 23 |
| Ctrl-Left | 26 | Ctrl-Right | 2 |
| F1 | 28 | F2 to F10 | -1 to -9 |

`INKEY()` takes the next key and returns its code, or 0 when none is
waiting; `INKEY(n)` waits up to `n` seconds for one, and `INKEY(0)` as
long as it takes.  `NEXTKEY()` is the next key's code, left where it
is, and `LASTKEY()` the last key's that was taken, by `INKEY()`, a
`READ` or a menu.  `KEYBOARD string` empties the keys typed ahead and
puts the string's characters there, read before any the user types;
`CLEAR TYPEAHEAD` empties them.

```{.xbase .run}
KEYBOARD "ab"
? NEXTKEY(), INKEY(), INKEY(), INKEY(), LASTKEY()
```

```{.output .interp}
        97  97  98   0         98
```

```{.output .compiled}
        97         97         98          0         98
```

`SET KEY code TO procedure` calls the procedure when that key is
pressed in a `READ`, a menu or a wait for a key, with the program's
name, its line and the `READ`'s variable as arguments, as Clipper's
does; `SET KEY code TO` alone takes it off, and `SETKEY(code [,
block])` is the same with a code block.

Esc stops a program, when `SET ESCAPE` is on (as it starts): between
two statements, or while `ACCEPT`, `INPUT` or `WAIT` waits, the
interpreter writes dBASE III's "*** INTERRUPTED ***", the programs it
was called from, and asks "Cancel, Ignore, or Suspend? (C, I, or S)"
as it does for an error ([chapter 15](15-errors.md)); Ignore goes on
where it stopped.  `ON ESCAPE command` runs the command for Esc
instead, and `ON KEY command` runs its command between statements
while any key is waiting -- the key left waiting, for `INKEY()` to
take (dBASE III PLUS's; `DO procedure` as the command calls it).  `ON
ESCAPE` and `ON KEY` alone take them off.

## Menus {#menus}

Clipper's menu is a set of `@ ... PROMPT`s and a `MENU TO`:

```
@ row, col PROMPT text [MESSAGE message]
MENU TO name
```

`MENU TO` shows the prompts, the current one highlighted, and its
message on the row `SET MESSAGE TO row` names; the arrows move from
one to the next (round from the last to the first with `SET WRAP ON`),
a prompt's first letter chooses it, and Enter chooses the current one.
The variable is given the number of the one chosen, from 1, or 0 for
Esc.

```{.xbase .run .screen}
CLEAR
@ 1,2 PROMPT "Add"
@ 2,2 PROMPT "Change"
@ 3,2 PROMPT "Quit"
MENU TO choice
@ 5,0 SAY "chose " + LTRIM(STR(choice))
```

```{.input}
c
```

```{.output .screen}

  Add
  Change
  Quit

chose 2
```

`ACHOICE(top, left, bottom, right, array)` is a menu of an array's
strings in a window, the number of the one chosen its value (0 for
Esc); `ALERT(message, options)` asks a question in a box, the options
its answers, and returns the number of the one chosen.  dBASE IV's and
FoxPro's menus are there as well: `DEFINE MENU`, `DEFINE PAD`, `DEFINE
POPUP`, `DEFINE BAR`, `ON PAD ... ACTIVATE POPUP`, `ON SELECTION`,
`ACTIVATE MENU` and `ACTIVATE POPUP`, with the functions `PAD()`,
`BAR()`, `POPUP()` and `PROMPT()` that say what was chosen.

## Colour and the screen's contents {#colour}

`SET COLOR TO standard [, enhanced]` and `SETCOLOR([colours])` set the
colours of what is written: the standard pair for `SAY` and the
console, the enhanced for `GET`s and a menu's current prompt, each pair
foreground and background by Clipper's letters (`W` white, `N` black,
`B` blue, `G` green, `R` red, `BG` cyan, `RB` magenta, `GR` brown,
`+` bright, `*` blinking: `"W+/B, N/W"`).  `SETCOLOR()` returns the
setting it replaces.  The terminal shows them as its own colours.

`SAVESCREEN(top, left, bottom, right)` returns that part of the screen
as a string, two bytes a cell as Clipper's are (four under `SET
CODEPAGE TO UTF8`, [chapter 4](04-data.md)), and `RESTSCREEN(top, left,
bottom, right, string)` puts it back, there or anywhere else of its
size; `SAVE SCREEN` and `RESTORE SCREEN` do it with the whole screen.
`SCROLL(top, left, bottom, right, n)` moves the rectangle's rows up `n`
(down for a negative `n`, cleared for 0), and `DISPBOX(top, left,
bottom, right, frame)` draws a box: frame 1 single lines, 2 double, or
a string of its eight corner and side characters and the one to fill
it with.  `DISPBEGIN()` and `DISPEND()` hold what is written until the
end, and the terminal is given only what changed.

```{.xbase .run .screen}
CLEAR
@ 1,0 SAY "one"
@ 2,0 SAY "two"
s = SAVESCREEN(1, 0, 2, 4)
RESTSCREEN(4, 10, 5, 14, s)
@ 7,0 SAY "abc"
@ 8,0 SAY "def"
SCROLL(7, 0, 8, 5, 1)
DISPBOX(10, 0, 12, 6, 2)
```

```{.output .screen}

one
two

          one
          two

def


╔═════╗
║     ║
╚═════╝
```

`SETCURSOR(n)` shows the cursor or hides it (0), `SETMODE(rows, cols)`
changes the screen's size where the terminal can, and `TONE()` and
`SET BELL` ring the terminal's bell.

## Clipper's objects {#objects}

A compiled program's `READ` is CA's `GETSYS.PRG` -- `READMODAL()` over
the array `GetList` of Get objects that each `@ ... GET` adds to -- and
a program may use its pieces itself: `GETNEW()` makes a Get,
`GETACTIVE()` is the one being edited, `GETAPPLYKEY()`,
`GETPREVALIDATE()`, `GETPOSTVALIDATE()`, `GETREADER()` and
`GETDOSETKEY()` are its steps, and `READVAR()`, `READINSERT()`,
`READKILL()`, `READUPDATED()` and `READFORMAT()` its state.  A Get's
instance variables and methods are those of the guide (`:varGet()`,
`:buffer`, `:home()`, `:setFocus()` and the rest).

A TBrowse object is Clipper's table on the screen: `TBROWSEDB(top,
left, bottom, right)` makes one over the current table, `TBCOLUMNNEW(
heading, block)` a column for it, and the program's loop of
`:stabilize()` and the movement methods (`:down()`, `:pageDown()`,
`:panRight()` and the rest) is the guide's.  `BROWSE()` and
`DBEDIT()` are tables built of it, and `MEMOEDIT(text, top, left,
bottom, right)` edits a string, a memo field's say, in a window and
returns it (Ctrl-W keeping it, Esc not).
