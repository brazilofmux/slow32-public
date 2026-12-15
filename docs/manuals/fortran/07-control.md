# Control

Statements are executed in the order of the source, except where a
control statement says otherwise (F77 11, F90 8).  This chapter gives
the `IF` statements and construct, `SELECT CASE`, the `DO` loop in its
forms, `GO TO`, `CONTINUE`, `STOP` and `PAUSE`.  `CALL` and `RETURN`
are in chapter 10, and `WHERE` and `FORALL` in chapter 8.

## Constructs and their names

A **construct** is a block of statements between a statement that
opens it and one that closes it: `IF (e) THEN` and `END IF`, `SELECT
CASE` and `END SELECT`, `DO` and `END DO`.  Constructs nest, each
wholly inside the other.  In Fortran 90 a construct may have a name,
written before its first statement with a colon and after its last:

```{.fortran .free}
outer: do i = 1, n
   ...
end do outer
```

The name is then on the last statement, and may be on `ELSE IF`,
`ELSE` and `CASE`, and on `CYCLE` and `EXIT` (section 7.6); where it
is written it must match.  A construct name is the name of nothing
else in its program unit.

## GO TO

The **unconditional** `GO TO l` goes to the statement labelled `l`.

The **computed** `GO TO (l1, l2, ..., ln), i` goes to the `i`th label
of its list.  When `i` is less than 1 or more than `n`, it goes on to
the next statement.  The comma before `i` may be left out.

The **assigned** `GO TO v` goes to the label last given the integer
variable `v` by `ASSIGN l TO v`; a list of the labels it may be,
`GO TO v, (l1, l2, ...)`, may follow it.  `ASSIGN` may also give `v`
the label of a `FORMAT`, for a `READ` or `WRITE` to use as its format.
A variable given a label by `ASSIGN` holds no integer a program can
use.  Fortran 95 deleted `ASSIGN` and the assigned `GO TO` (section
1.2).

A `GO TO` may leave a `DO` loop or an `IF` construct at any point, but
may not go into one from outside it.  f77 refuses a jump from before a
loop into its range, which would start the loop with no count;
gfortran takes it with a warning:

```{.fortran .refuse expect="a jump from before a DO loop into its range"}
      PROGRAM INTO
      GO TO 10
      DO 20 I = 1, 5
   10 X = 1.0
   20 CONTINUE
      END
```

A jump out of a loop and back into it, FORTRAN 66's extended range,
compiles as the program means it, and so does a jump into a block of an
`IF` construct, which old programs make and gfortran takes as a legacy
extension.  A `GO TO` to the `END IF` of a
construct from inside it leaves the construct; from outside, it is a
feature Fortran 95 deleted, and f77 warns of it in free form.

## IF

The **arithmetic** `IF (e) l1, l2, l3` goes to `l1`, `l2` or `l3` as
the integer or real value `e` is less than zero, zero or greater than
zero.  Two or three of the labels may be the same.

The **logical** `IF (e) s` executes the statement `s` if the `LOGICAL`
value `e` is true.  `s` is any executable statement but one that opens
or closes a construct, or another logical `IF`.

The **IF construct** chooses one block of statements:

```{.fortran}
      IF (e1) THEN
         block 1
      ELSE IF (e2) THEN
         block 2
      ELSE
         block 3
      END IF
```

The first block whose condition is true is executed, or the `ELSE`
block when none is; then the statement after `END IF`.  There may be
any number of `ELSE IF` blocks, and the `ELSE` block may be left out.
`ENDIF` and `ELSEIF` may be written as one word, in free form too.

```{.fortran .free .run}
program grade
  implicit none
  integer :: i, mark(4)
  mark = (/ 91, 78, 55, 80 /)
  do i = 1, 4
    test: if (mark(i) >= 90) then
      print *, mark(i), 'A'
    else if (mark(i) >= 80) then test
      print *, mark(i), 'B'
    else if (mark(i) >= 70) then test
      print *, mark(i), 'C'
    else test
      print *, mark(i), 'below'
    end if test
  end do
end program grade
```

```{.output}
          91 A
          78 C
          55 below
          80 B
```

## SELECT CASE

The `SELECT CASE` construct of Fortran 90 chooses a block by the value
of an `INTEGER`, `CHARACTER` or `LOGICAL` expression (F90 8.1.3):

```{.fortran .free}
select case (expr)
case (selector)
   block
case (selector)
   block
case default
   block
end select
```

A selector is a list of constants, each a value or, for an `INTEGER`
or `CHARACTER` expression, a range: `low:high` holds the values from
`low` to `high`, `low:` those from `low` up and `:high` those up to
`high`.  The block of the `CASE` that holds the expression's value is
executed, or `CASE DEFAULT`'s block if none does, or none if there is
no `CASE DEFAULT`.  `CASE DEFAULT` may stand anywhere among the
`CASE`s.  No value may be in two `CASE`s, which f77 checks.  `CHARACTER`
values are compared as the relational operators compare them (section
6.2), so `'pear'` is in `CASE ('pear ')`.  A `REAL` or `COMPLEX`
expression is refused.

```{.fortran .free .run}
program kinds
  implicit none
  integer :: k
  character(len=5) :: word(3)
  word = (/ 'pear ', 'kiwi ', 'onion' /)
  do k = 0, 12, 4
    select case (k)
    case (:0)
      print *, k, 'none'
    case (1:4, 9)
      print *, k, 'few'
    case default
      print *, k, 'many'
    end select
  end do
  do k = 1, 3
    select case (word(k))
    case ('pear', 'plum')
      print *, word(k), ' pome'
    case ('a':'l')
      print *, word(k), ' early'
    case default
      print *, word(k), ' other'
    end select
  end do
end program kinds
```

```{.output}
           0 none
           4 few
           8 many
          12 many
 pear  pome
 kiwi  early
 onion other
```

## DO

The **counted DO loop** executes the statements of its range a number
of times worked out when the loop starts:

```{.fortran}
      DO 10 I = m1, m2, m3
         range
   10 CONTINUE
```

The range runs from the statement after the `DO` to the terminal
statement, the one labelled `10`, and includes it.  The **DO
variable** `I` is a scalar `INTEGER`, `REAL` or `DOUBLE PRECISION`
variable, and `m1`, `m2` and `m3` are expressions of any of those
types; `m3` may be left out, and is then 1.  A comma may follow the
label: `DO 10, I = 1, N`.  A `REAL` or `DOUBLE PRECISION` DO variable
is a feature Fortran 95 deleted (section 1.2).

The **iteration count** is `MAX(INT((m2 - m1 + m3) / m3), 0)`, worked
out from the values the three have when the `DO` is executed (F77
11.10.3, F90 8.1.4.4.1).  A loop whose count is zero is not executed at
all.  Changing `N` in the range of `DO 10 I = 1, N` does not change how
many times the loop runs.  The DO variable is set to `m1`, and stepped
by `m3` after each pass; when the loop is done it holds the value it
would have had on the pass after the last.  A `REAL` DO variable is
counted the same way, so `DO 10 X = 0.0, 1.0, 0.1` runs eleven times
or ten, as the rounding of 0.1 falls: here eleven.

```{.fortran .run}
      PROGRAM COUNT
      INTEGER I, K, N
      K = 0
      DO 10 I = 5, 1
         K = K + 1
   10 CONTINUE
      PRINT *, K, I
      DO 20 I = 1, 10, 3
   20 CONTINUE
      PRINT *, I
      N = 3
      K = 0
      DO 30 I = 1, N
         N = 10
         K = K + 1
   30 CONTINUE
      PRINT *, K, N
      END
```

```{.output}
           0           5
          13
           3          10
```

`m3` must not be zero.  f77 does not check it: here such a loop is not
executed (the division by zero gives -1), where gfortran's runs once.

The DO variable must not be changed in the range of its loop.  f77
refuses an assignment to it, a `READ` into it, and another `DO` or
implied `DO` with it as its variable; a change made by a procedure the
loop calls, through an argument or `COMMON`, is not seen, and its
effect is undefined.

```{.fortran .free .refuse expect="I cannot be changed inside the DO loop it controls"}
program skip
  integer :: i
  do i = 1, 10
    if (mod(i, 3) == 0) i = i + 1
    print *, i
  end do
end program skip
```

**The terminal statement.**  A labelled `DO` ends on an executable
statement.  It may not be an unconditional or assigned `GO TO`, an
arithmetic `IF`, `RETURN`, `STOP`, `EXIT`, `CYCLE`, `END`, another
`DO`, or a statement that opens or closes a construct (F77 11.10, F90
8.1.4.1.2); a logical `IF` may, whatever its statement.  `CONTINUE` is
the usual one.  Two or more loops may end on the same statement, each
lying wholly in the one outside it.

```{.fortran .refuse expect="a GO TO cannot end DO 10: CONTINUE can"}
      PROGRAM ENDS
      DO 10 I = 1, 5
         IF (I .EQ. 3) GO TO 20
   10 GO TO 15
   15 CONTINUE
   20 CONTINUE
      END
```

**END DO.**  A loop may end with `END DO` instead (MIL-STD-1753, then
Fortran 90), and the `DO` then needs no label: `DO I = 1, N` ... `END
DO`.  A labelled `DO` may end on a labelled `END DO`.

**DO WHILE.**  `DO WHILE (e)` executes its range as long as the
`LOGICAL` `e` is true, tested before each pass.  It ends with `END DO`
or, labelled as `DO 10 WHILE (e)`, at the statement with the label.

**DO with no control.**  In Fortran 90 a `DO` with no control at all
runs until an `EXIT`, a `GO TO` or a `RETURN` leaves it.

## CYCLE and EXIT

`CYCLE` ends the current pass of a loop and goes on to the next, as a
`GO TO` the terminal statement would.  `EXIT` leaves the loop for the
statement after it.  Without a name each applies to the innermost loop
around it; with one, to the loop of that name, which may be an outer
one (F90 8.1.4.4.3, 8.1.4.4.4).  `EXIT` from an `IF` or `SELECT CASE`
construct is Fortran 2008's, and is refused.

```{.fortran .free .run}
program walk
  implicit none
  integer :: i, j, n
  outer: do i = 1, 4
    do j = 1, 4
      if (j > i) cycle outer
      if (i == 4) exit outer
      write (*, '(2i2)', advance='no') i, j
    end do
  end do outer
  print *
  n = 27
  i = 0
  do
    if (n == 1) exit
    if (mod(n, 2) == 0) then
      n = n / 2
    else
      n = 3*n + 1
    end if
    i = i + 1
  end do
  print *, i, 'steps'
end program walk
```

```{.output}
 1 1 2 1 2 2 3 1 3 2 3 3
         111 steps
```

## CONTINUE

`CONTINUE` does nothing.  It is the usual terminal statement of a
labelled `DO`, and a place to put a label.

## STOP and PAUSE

`STOP` ends the program, closing its files.  `STOP n`, with `n` a
string of digits (five at most, by the standard), ends it with `n` as
its exit status, of which a POSIX host keeps the low eight bits;
`STOP 'text'` writes `STOP` and the text to standard error first, and
it and `STOP` alone end with status 0 (section 1.5).  Fortran 2008's
`ERROR STOP` is not taken.

`PAUSE`, `PAUSE n` and `PAUSE 'text'` write `PAUSE` and `n` or the
text to standard error, and the program goes on.  gfortran waits for
`go` at the terminal; a program here has no operator.  Fortran 95
deleted `PAUSE` (section 1.2).

## END

`END` ends a program unit.  Reached in the main program it ends the
program as `STOP` does; reached in a subprogram it returns as `RETURN`
does.
