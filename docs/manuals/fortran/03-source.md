# The source program

A source is a text file of lines in one of two forms, fixed or free,
as its name says (section 2.4).  This chapter gives the rules of each
form, of names and labels, and of how a source divides into program
units and a unit into its statements.

## Characters

A source is ASCII.  Outside character constants, lower-case letters are
the upper-case ones: `print`, `Print` and `PRINT` are one keyword, and
`total` and `TOTAL` one name.  Inside a character constant every
character stands for itself, and a character constant may hold any
byte but a newline, those above 127 included, which pass through to
the program unchanged.

There are no reserved words.  `IF`, `DO`, `END` and `FORMAT` are names
like any others where a name is wanted, as both forms have it:

```{.fortran .run}
      PROGRAM WORDS
      INTEGER IF, DO, END
      IF = 1
      DO = 2
      END = IF + DO
      IF (END .EQ. 3) PRINT *, 'END IS', END
      END
```

```{.output}
 END IS           3
```

## Fixed form

Fixed form is the form of the punched card, FORTRAN 77's (F77 3.2):

| Columns | |
|---|---|
| 1-5 | the statement's label, if it has one |
| 6 | blank or `0` on a statement's first line; any other character marks a continuation line |
| 7-72 | the statement |
| 73 on | ignored: the card's sequence number, if any |

A line with `C`, `c` or `*` in column 1 is a comment, and so is a line
of nothing but blanks.  So is a line with `D` or `d` in column 1, which
some compilers take as a debugging line to be compiled on request; f77
never compiles it.  On any line, a `!` outside a character constant
begins a comment that runs to the end of the line, and a line with `!`
as its first character that is not a blank is a comment line.

A line shorter than 72 columns is taken as if blanks filled it out,
which matters only in a character or Hollerith constant continued on
the next line.  A tab in columns 1 to 6 moves to column 7, as DEC's
compilers have it: a digit 1 to 9 just after the tab marks a
continuation line.

A statement is its first line and any number of continuation lines,
up to 8,192 characters of statement once its blanks are taken out
(below).  The standards allow 19 continuation lines in fixed form.
Comment lines may stand between a statement's lines.

`;` ends a statement, and another may follow it on the same line, as
Fortran 90 allows in both forms.  A label can only be on a line's
first statement, in columns 1 to 5, and continuation lines after the
line continue its last statement.

```{.fortran .run}
C     A COMMENT LINE, AND A STATEMENT ON THREE LINES
      PROGRAM CARDS
      TOTAL = 1.0 +
     1        2.0 +
     2        3.0
      WRITE (*, 10) TOTAL    ! A COMMENT AFTER A STATEMENT
   10 FORMAT (' TOTAL', F6.1)
      N = 2; M = 3; PRINT *, N * M
      END
```

```{.output}
 TOTAL   6.0
           6
```

Blanks mean nothing in fixed form outside a character constant, a
Hollerith constant and the `H` edit descriptor: `GO TO`, `GOTO` and
`G O T O` are one statement, and `DO 10 I = 1, 5` begins a loop while
`DO 10 I = 1. 5` assigns 1.5 to the variable `DO10I`.

Column 72 is the end of a line even inside a character constant.  A
constant whose closing quote is past it, or which has none, is refused
with the same message:

```{.fortran .refuse expect="a character constant runs off the line"}
      PROGRAM OPEN
      PRINT *, 'THIS CONSTANT HAS NO CLOSING QUOTE
      END
```

## Free form

Free form is Fortran 90's (F90 3.3.1):

- A line runs to its end, with no columns: a statement may begin
  anywhere.  The standard allows 132 characters a line and 39
  continuation lines; f77 takes any number of either, up to the
  statement's limit of 8,192 characters.
- `!` outside a character constant begins a comment, to the end of the
  line.
- `&` as the last character of a line that is not a blank or a
  comment continues the statement on the next line that is not a
  comment.  If that line's first character that is not a blank is
  `&`, the statement goes on after it; otherwise from that line's
  first character that is not a blank.
- A character constant continued so goes on right after the next
  line's `&`, and its blanks before the first `&` are part of it.
- `;` ends a statement, and another may follow on the same line.
- A label is 1 to 5 digits at the start of a statement, before a
  blank.

```{.fortran .free .run}
program free
  implicit none
  character(len=40) :: s
  integer :: total
  total = 1 + &
          2 + &   ! a comment after the &
    &     3
  s = 'a string that goes &
      &on'
  print *, total, trim(s)
10 print *, "it's"; print *, 'say "hi"'
end program free
```

```{.output}
           6 a string that goes on
 it's
 say "hi"
```

In free form a blank ends a name or a keyword, and the standard wants
one between a keyword and a name that follows it, `INTEGER I` and not
`INTEGERI`.  f77 does not insist: it reads a statement with the blanks
it needs to tell its tokens apart, and a statement that leaves one out
is read as fixed form would read it.  gfortran refuses such a
statement, so a program meant for both should have its blanks.  The
optional blanks of keywords, `END DO` or `ENDDO`, `GO TO` or `GOTO`,
`ELSE IF` or `ELSEIF`, are as the standard has them.

## Names

A name is a letter followed by up to 62 more letters, digits, `_` or
`$`.  FORTRAN 77 allows six letters and digits, and Fortran 90 31
characters with `_`; `$` is DEC's and IBM's.  A longer name is
refused.

A program unit's name, a `COMMON` block's and an entry's are external
names, which the linker sees.  Section 2.3 gives their spelling: the
name in upper case, a module procedure's after its module's name and
a dot.  An external name that is one of the C library's, `EXIT` or
`PRINTF`, is a different name from the library's, which are in lower
case.

## Statement labels

A label is one to five digits, and its leading zeros are not part of
it: `00010` is `10`.  In fixed form it is in columns 1 to 5, anywhere
among them.  Each label belongs to one statement of its program unit
(an internal procedure is a unit of its own for this), and a label
that is referred to must be on a statement there:

```{.fortran .refuse expect="statement label 10 is on two statements"}
      PROGRAM TWICE
      GO TO 10
   10 X = 1.0
   10 X = 2.0
      END
```

## Program units

A source is any number of program units, one after another, each ended
by its `END` statement:

- the main program, which begins with a `PROGRAM` statement or with no
  header at all.  A program has one.
- a `SUBROUTINE`, called by `CALL`, and a `FUNCTION`, called from an
  expression (chapter 10).
- a `BLOCK DATA`, with or without a name, which gives initial values
  to variables in `COMMON` (chapter 5).
- a `MODULE`, which holds declarations and procedures that other units
  take by `USE` (chapter 10).

```{.fortran .run}
      BLOCK DATA INIT
      COMMON /C/ K
      DATA K /42/
      END
      SUBROUTINE SHOW
      COMMON /C/ K
      INTEGER TWICE
      PRINT *, 'K IS', K, TWICE(K)
      END
      INTEGER FUNCTION TWICE(I)
      TWICE = 2 * I
      END
      CALL SHOW
      END
```

```{.output}
 K IS          42          84
```

A main program, an external subprogram or a module procedure may end
with `CONTAINS` and internal procedures, which see their host's names
(chapter 10).  An internal procedure may not contain internal
procedures of its own:

```{.fortran .free .refuse expect="cannot contain internal procedures"}
program host
  call outer
contains
  subroutine outer
    call inner
  contains
    subroutine inner
    end subroutine inner
  end subroutine outer
end program host
```

The units of a program may be in one source or in several, compiled
in one command (section 2.2).  A module comes before the units that
use it.

## The order of statements

Within a program unit, statements come in this order (F90 2.3.1):

1. The unit's header: `PROGRAM`, `FUNCTION`, `SUBROUTINE`, `MODULE` or
   `BLOCK DATA`.
2. `USE` statements.
3. `IMPLICIT NONE`, then the other `IMPLICIT` statements.  `PARAMETER`
   statements may come among these, and `FORMAT` and `ENTRY`
   statements.
4. The other specifications in any order: type statements and their
   attributes, derived-type definitions, interface blocks,
   `DIMENSION`, `COMMON`, `EQUIVALENCE`, `EXTERNAL`, `INTRINSIC`,
   `SAVE`, `NAMELIST`, `PARAMETER` and `DATA`; and statement function
   definitions.  A `PARAMETER` comes before the first use of its
   names.
5. The executable statements, and `FORMAT` and `ENTRY` among them.
6. `CONTAINS` and the internal or module procedures.
7. `END`.

Comment lines and `INCLUDE` lines may be anywhere.

A specification after the first executable statement is refused,
since the statements before it have already used its names:

```{.fortran .refuse expect="a type statement after the first executable statement"}
      SUBROUTINE LATE(Y)
      A = Y
      INTEGER A
      Y = A
      END
```

FORTRAN 77 and Fortran 90 also let a `DATA` statement stand among the
executable statements.  f77 does not: it wants `DATA` before the first
executable statement, as FORT370 does, and refuses one after it.  A
`DATA` statement's values are the variable's from the start of the
program wherever it stands, so moving it up changes nothing.

```{.fortran .refuse expect="DATA after the first executable statement"}
      PROGRAM LATEDATA
      X = 1.0
      DATA Y /2.0/
      PRINT *, X + Y
      END
```

## INCLUDE

`INCLUDE` copies a text into the source in its place, as MIL-STD-1753
and Fortran 90 have it.  It is a line of its own, written in any of
three ways:

```{.fortran}
      INCLUDE 'common.inc'
      INCLUDE (COMMON)
      INCLUDE COMMON
```

The text is the file of that name, beside the source or in the
current directory, as written or in lower case, with or without `.f`,
`.for` or `.inc` after it: the second and third lines above find
`common.inc`.  A name may have a directory, `INCLUDE 'inc/sizes.inc'`.

The text is lines in the form of the source that includes it,
statements or parts of the unit.  A text may include another, eight
deep, but not one it is being read from.  A message about a line of
an included text names the text and gives the line's number in it
(section 2.5).

Here a text that the next example includes:

```{.file name="sizes.inc"}
      INTEGER N
      PARAMETER (N = 4)
      COMMON /BLK/ A(N)
```

```{.fortran .run}
      PROGRAM INC
      INCLUDE 'sizes.inc'
      A(N) = 2.5
      PRINT *, N, A(N)
      END
```

```{.output}
           4   2.50000000
```
