# Embedded SQL

A COBOL program can work with an SQL database by writing SQL
statements among its own, each between `EXEC SQL` and `END-EXEC`.
Data moves between the database and the program's own items, which an
SQL statement names with a colon: `:STAFF-NAME`.  This is the embedded
SQL of the SQL-92 standard and of IBM's DB2, which most COBOL
programs with SQL were written for.

On SLOW-32 the database is SQLite, built into the program, or a
PostgreSQL server reached over the network.  The compiler does the
precompiling itself: there is no separate step, and a program without
SQL does not carry SQLite.

## A first program

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STAFF-SQL.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
           EXEC SQL INCLUDE SQLCA END-EXEC.
       01  STAFF-ID            PIC 9(4).
       01  STAFF-NAME          PIC X(12).
       01  STAFF-PAY           PIC 9(5)V99.
       01  DEPT-WANTED         PIC X(5).
       01  TOTAL-PAY           PIC 9(7)V99.
       PROCEDURE DIVISION.
           EXEC SQL DROP TABLE IF EXISTS STAFF END-EXEC.
           EXEC SQL
               CREATE TABLE STAFF (ID INTEGER PRIMARY KEY,
                   NAME CHAR(12), DEPT CHAR(5), PAY DECIMAL(7,2))
           END-EXEC.
           EXEC SQL INSERT INTO STAFF VALUES
               (10, 'ADA', 'MATHS', 1500.00),
               (20, 'ALAN', 'MATHS', 1650.50),
               (30, 'GRACE', 'NAVY', 1800.25)
           END-EXEC.
           MOVE 40 TO STAFF-ID.
           MOVE 'HOWARD' TO STAFF-NAME.
           MOVE 1200 TO STAFF-PAY.
           EXEC SQL INSERT INTO STAFF VALUES
               (:STAFF-ID, :STAFF-NAME, 'NAVY', :STAFF-PAY)
           END-EXEC.
           DISPLAY 'INSERT ' SQLCODE ' ' SQLSTATE.
           EXEC SQL INSERT INTO STAFF VALUES
               (:STAFF-ID, :STAFF-NAME, 'NAVY', :STAFF-PAY)
           END-EXEC.
           DISPLAY 'AGAIN  ' SQLCODE ' ' SQLSTATE.
           MOVE 30 TO STAFF-ID.
           EXEC SQL SELECT NAME, PAY INTO :STAFF-NAME, :STAFF-PAY
               FROM STAFF WHERE ID = :STAFF-ID
           END-EXEC.
           DISPLAY 'ID 30  ' STAFF-NAME ' ' STAFF-PAY.
           MOVE 'MATHS' TO DEPT-WANTED.
           EXEC SQL SELECT SUM(PAY) INTO :TOTAL-PAY FROM STAFF
               WHERE DEPT = :DEPT-WANTED
           END-EXEC.
           DISPLAY 'MATHS  ' TOTAL-PAY.
           EXEC SQL DECLARE BY-PAY CURSOR FOR
               SELECT NAME, PAY FROM STAFF ORDER BY PAY DESC
           END-EXEC.
           EXEC SQL OPEN BY-PAY END-EXEC.
           PERFORM UNTIL SQLCODE NOT = 0
               EXEC SQL FETCH BY-PAY INTO :STAFF-NAME, :STAFF-PAY
               END-EXEC
               IF SQLCODE = 0
                   DISPLAY '       ' STAFF-NAME ' ' STAFF-PAY
               END-IF
           END-PERFORM.
           DISPLAY 'END    ' SQLCODE ' ' SQLSTATE.
           EXEC SQL CLOSE BY-PAY END-EXEC.
           STOP RUN.
```

```{.output}
INSERT +000000000 00000
AGAIN  -000000803 23000
ID 30  GRACE        01800.25
MATHS  0003150.50
       GRACE        01800.25
       ALAN         01650.50
       ADA          01500.00
       HOWARD       01200.00
END    +000000100 02000
```

Any item of the program can be a *host variable*; a `BEGIN DECLARE
SECTION` and `END DECLARE SECTION` around them are taken and not
needed.  A `SELECT ... INTO` reads one row into host variables.  A
query of many rows is read through a *cursor*: `DECLARE` names the
query, `OPEN` runs it, each `FETCH` takes the next row, and `CLOSE`
ends it.  A `CREATE TABLE` or any other SQL statement can be written
the same way; the `DROP TABLE IF EXISTS` first lets the program be run
again on the same data.

## Status: SQLCODE, SQLSTATE and the SQLCA

After each statement the program learns how it went through two
items:

| SQLCODE | SQLSTATE | Meaning |
|---|---|---|
| 0 | `00000` | success |
| 100 | `02000` | no row: a `SELECT INTO` found none, or a `FETCH` is past the last |
| -803 | `23000` | a duplicate key |
| -305 | `22002` | a null value fetched into a host variable without an indicator |
| -304 | `22003` | a number too large for its host variable, which is left unchanged |
| negative | the class that fits | any other error: `42000` for a syntax error or an unknown name |

A character value cut short on its way into a host variable gives
SQLSTATE `01004`, a warning, with SQLCODE 0.

`EXEC SQL INCLUDE SQLCA END-EXEC` in WORKING-STORAGE declares DB2's
*SQL communication area*: SQLCODE, SQLSTATE, the database's message in
SQLERRMC (its length in SQLERRML), the number of rows a statement
touched in `SQLERRD(3)`, and the warning flags.  A program may declare
SQLCODE (`PIC S9(9) COMP-5`) or SQLSTATE (`PIC X(5)`) itself instead, as
SQL-92 has it.  `INCLUDE` of another name copies a member, as `COPY`
does.

`WHENEVER` saves testing after every statement:

```
EXEC SQL WHENEVER {SQLERROR | SQLWARNING | NOT FOUND}
    {CONTINUE | GO TO paragraph} END-EXEC
```

It holds from where it is written to the end of the program, for the
statements after it in the source.

### Null values

A column may hold no value, *null*.  An SQL statement can name an
*indicator* after a host variable, a `PIC S9(4) COMP-5` item: a
`FETCH` or `SELECT INTO` sets it to -1 when the value is null, leaving
the host variable unchanged, and to 0 otherwise, or to the value's
full length when a character value was cut short.  Before an
`INSERT` or `UPDATE`, -1 in the indicator stores a null.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. NULLS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
           EXEC SQL INCLUDE SQLCA END-EXEC.
       01  STAFF-NAME          PIC X(12).
       01  STAFF-DEPT          PIC X(5) VALUE '?'.
       01  DEPT-IND            PIC S9(4) COMP-5.
       PROCEDURE DIVISION.
           EXEC SQL WHENEVER NOT FOUND GO TO NONE-LEFT END-EXEC.
           EXEC SQL WHENEVER SQLERROR GO TO SQL-FAILED END-EXEC.
           EXEC SQL DROP TABLE IF EXISTS STAFF END-EXEC.
           EXEC SQL CREATE TABLE STAFF (ID INTEGER PRIMARY KEY,
               NAME CHAR(12), DEPT CHAR(5))
           END-EXEC.
           EXEC SQL INSERT INTO STAFF (ID, NAME) VALUES (50, 'JOHN')
           END-EXEC.
           EXEC SQL SELECT NAME, DEPT
               INTO :STAFF-NAME, :STAFF-DEPT :DEPT-IND
               FROM STAFF WHERE ID = 50
           END-EXEC.
           DISPLAY FUNCTION TRIM(STAFF-NAME) ' IN ' STAFF-DEPT
               ', INDICATOR ' DEPT-IND.
           EXEC SQL SELECT NAME INTO :STAFF-NAME FROM STAFF
               WHERE ID = 99
           END-EXEC.
           DISPLAY 'NOT REACHED'.
       NONE-LEFT.
           DISPLAY 'NO ROW: ' SQLSTATE.
           EXEC SQL SELECT NOSUCH INTO :STAFF-NAME FROM STAFF
           END-EXEC.
           STOP RUN.
       SQL-FAILED.
           DISPLAY 'FAILED: ' SQLSTATE ' ' SQLERRMC(1:SQLERRML).
           STOP RUN.
```

```{.output}
JOHN IN ?    , INDICATOR -00001
NO ROW: 02000
FAILED: 42000 no such column: NOSUCH
```

## Transactions

A run's changes are a transaction until `EXEC SQL COMMIT END-EXEC`
makes them permanent or `ROLLBACK` undoes them.  A normal end of the
run, by `STOP RUN` or a `GOBACK` from the main program, commits, as DB2
does; a run that ends by an error does not.

## Dynamic SQL

A statement can be built while the program runs, in an item:

```
EXEC SQL EXECUTE IMMEDIATE :statement-text END-EXEC
EXEC SQL PREPARE name FROM :statement-text END-EXEC
EXEC SQL EXECUTE name [INTO :item ...] [USING :item ...] END-EXEC
EXEC SQL DECLARE cursor CURSOR FOR name END-EXEC
```

A prepared statement may have `?` where values go, supplied by
`USING` when it is executed, or when a cursor over it is opened.
`DEALLOCATE PREPARE name` lets it go.  SQL descriptors (`ALLOCATE
DESCRIPTOR`, `DESCRIBE`, `GET` and `SET DESCRIPTOR`) and `GET
DIAGNOSTICS` are there too, for programs that do not know a
statement's columns in advance.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DYNAMIC.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
           EXEC SQL INCLUDE SQLCA END-EXEC.
       01  STMT-TEXT           PIC X(80).
       01  ITEM-NAME           PIC X(10).
       01  ITEM-QTY            PIC 999.
       01  LOW-QTY             PIC 999.
       PROCEDURE DIVISION.
           EXEC SQL DROP TABLE IF EXISTS PARTS END-EXEC.
           MOVE 'CREATE TABLE PARTS (NAME CHAR(10), QTY INTEGER)'
               TO STMT-TEXT.
           EXEC SQL EXECUTE IMMEDIATE :STMT-TEXT END-EXEC.
           MOVE 'INSERT INTO PARTS VALUES (?, ?)' TO STMT-TEXT.
           EXEC SQL PREPARE ADD-PART FROM :STMT-TEXT END-EXEC.
           MOVE 'BOLT' TO ITEM-NAME. MOVE 250 TO ITEM-QTY.
           EXEC SQL EXECUTE ADD-PART USING :ITEM-NAME, :ITEM-QTY
           END-EXEC.
           MOVE 'NUT' TO ITEM-NAME. MOVE 40 TO ITEM-QTY.
           EXEC SQL EXECUTE ADD-PART USING :ITEM-NAME, :ITEM-QTY
           END-EXEC.
           MOVE 'GEAR' TO ITEM-NAME. MOVE 7 TO ITEM-QTY.
           EXEC SQL EXECUTE ADD-PART USING :ITEM-NAME, :ITEM-QTY
           END-EXEC.
           MOVE 'SELECT NAME, QTY FROM PARTS WHERE QTY < ? ORDER BY 1'
               TO STMT-TEXT.
           EXEC SQL PREPARE FIND-LOW FROM :STMT-TEXT END-EXEC.
           EXEC SQL DECLARE LOW-PARTS CURSOR FOR FIND-LOW END-EXEC.
           MOVE 100 TO LOW-QTY.
           EXEC SQL OPEN LOW-PARTS USING :LOW-QTY END-EXEC.
           PERFORM UNTIL SQLCODE NOT = 0
               EXEC SQL FETCH LOW-PARTS INTO :ITEM-NAME, :ITEM-QTY
               END-EXEC
               IF SQLCODE = 0
                   DISPLAY 'LOW: ' ITEM-NAME ITEM-QTY
               END-IF
           END-PERFORM.
           EXEC SQL CLOSE LOW-PARTS END-EXEC.
           STOP RUN.
```

```{.output}
LOW: GEAR      007
LOW: NUT       040
```

## Values between COBOL and SQL

| From | To | How |
|---|---|---|
| a numeric item without decimals | SQL | an integer |
| any other numeric item | SQL | its exact decimal text |
| an alphanumeric item | SQL | text, trailing spaces trimmed |
| SQL | a numeric item | the value read as a decimal number |
| SQL | an alphanumeric item | text, moved as by `MOVE` |

Character columns compare as SQL-92 has them, ignoring trailing
spaces, so `NAME = 'ADA'` finds a `CHAR(12)` value padded with them.
`COMP-1` and `COMP-2` items go as floating point.  DB2's `VARCHAR`
host variables, a group of a level-49 `PIC S9(4) COMP-5` length and a
level-49 text item, carry exactly the bytes their length counts.  A
group named as a host variable stands for its elementary items, in
order.

## Where the data is

With SQLite, the data is in files in the directory the environment
variable `COB_SQL_DIR` names, the current directory if it is not set:
one database file for each *schema*, named `<schema>.db`, and a list
of the schemas in the file `schemas`.  A schema is a user's tables;
the user is the environment variable `COB_SQL_USER`, or `PUBLIC`,
unless the program names one with `CONNECT [TO database] USER name`
(a word or a host variable), or Oracle's `CONNECT :name IDENTIFIED BY
:password`.  The database and the password are taken and not used:
there is one directory of data.  The other schemas' tables are reached as `schema.table`.
SQLite has no privileges, so `GRANT` and `REVOKE` succeed and change
nothing.  `CONNECT RESET` and `DISCONNECT` close the connection.

A copy of the `sqlite3` shell built for SLOW-32 can open the same files,
and so can SQLite on the host: they are ordinary SQLite databases.

## PostgreSQL

With the environment variable `COB_SQL_BACKEND=postgres`, the same
program works with a PostgreSQL server instead, connected as `psql`
connects, by these variables:

| Variable | Meaning |
|---|---|
| `PGHOSTADDR` | the server's IPv4 address, 127.0.0.1 if not set (the emulator has no name lookup) |
| `PGHOST` | the server's name, to match in the password file |
| `PGPORT` | the port, 5432 if not set |
| `PGUSER`, `PGDATABASE` | who connects (`postgres` if not set), and to which database (the user's name if not set) |
| `PGPASSWORD` | the password; else the file `PGPASSFILE` names, or `~/.pgpass` |

The client speaks PostgreSQL's protocol itself, with SCRAM-SHA-256 or
plain passwords (MD5 is refused).  The program's statements go to the
server as written, host variables bound as text; SQLCODE is derived
from the server's SQLSTATE, as DB2 would give it (23505 is -803, 23502
-407, 42xxx -204, 22xxx -302).  A cursor for `UPDATE ... WHERE CURRENT
OF` is not available with PostgreSQL.

A statement that fails undoes itself only: the transaction goes on, as it
does with SQLite, and `COMMIT` keeps what the other statements did.  A number
with decimals put into an integer column is rounded by the server.

## What SQLite does not do

SQLite is not all of SQL-92, and its limits are the program's:

- Views are read-only; there is no `CREATE DOMAIN`, no `INFORMATION_SCHEMA`,
  and no `DROP ... CASCADE`.
- Division by zero gives null, not an error, and a scalar subquery of
  several rows gives its first, not an error.
- A string longer than its column is stored whole: SQLite keeps no
  length.
- Cursors move forward only: `FETCH PRIOR`, `FIRST`, `LAST` and
  `ABSOLUTE` are not available.

The NIST SQL Test Suite's embedded COBOL programs are this
implementation's test: 421 of its 429 programs compile and run, and the
tests that fail are, nearly all, SQLite's limits above.
