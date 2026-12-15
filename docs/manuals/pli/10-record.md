# Record input and output

Record I/O moves whole records between a file and a variable, with no
conversion: READ, WRITE, REWRITE and DELETE.  This chapter covers the
statements, sequential and keyed datasets, files of bytes, and
sorting.

## Record files

A record file is declared FILE RECORD, with attributes that say how
it is used:

| Attribute | Meaning |
|---|---|
| `INPUT`, `OUTPUT`, `UPDATE` | read, write, or read and rewrite |
| `SEQUENTIAL` | records in order (the default) |
| `DIRECT` | records by key, in any order |
| `KEYED` | records have keys: KEY, KEYFROM and KEYTO may be used |
| `BUFFERED`, `UNBUFFERED` | SEQUENTIAL only; BUFFERED is the default.  The EVENT option needs UNBUFFERED (or DIRECT) |
| `EXCLUSIVE` | DIRECT UPDATE KEYED, its records locked for the task that reads them |
| `ENVIRONMENT(...)` | PL/I (F)'s options: CONSECUTIVE, INDEXED, REGIONAL(1), F(n), V(n), and the like are accepted and ignored; TYPE(U) makes a file of bytes |

INPUT, OUTPUT, UPDATE, SEQUENTIAL and DIRECT may be given on OPEN
instead, so one file can be loaded and then read in one run.  On MVS
the DD decides what kind of data set a file is.  On SLOW-32 there are
two kinds, a sequential dataset and a keyed one, and KEYED says
which.

The statements:

| Statement | Does |
|---|---|
| `READ FILE(f) INTO(v);` | the next record into v |
| `READ FILE(f) INTO(v) KEY(k);` | the record with key k |
| `READ FILE(f) SET(p);` | the next record, in a buffer p points to |
| `READ FILE(f) INTO(v) KEYTO(k);` | the next record, and its key into k |
| `WRITE FILE(f) FROM(v);` | v as a new record |
| `WRITE FILE(f) FROM(v) KEYFROM(k);` | v as a new record with key k |
| `REWRITE FILE(f) FROM(v);` | v over the record last read |
| `REWRITE FILE(f) FROM(v) KEY(k);` | v over the record with key k |
| `DELETE FILE(f) KEY(k);` | the record with key k, or the one last read |
| `UNLOCK FILE(f) KEY(k);` | an EXCLUSIVE file's record k unlocked |
| `LOCATE b FILE(f);` | a new record for the BASED variable b to be built in |
| `READ FILE(f) IGNORE(n);` | the next n records passed over |

`READ FILE(f);` alone is `IGNORE(1)`, as in PL/I (F).

READ, WRITE, REWRITE and DELETE take an `EVENT(e)` option on an
UNBUFFERED or DIRECT file.  pli does the statement at once; a WAIT
for e then raises the ENDFILE, KEY, RECORD or TRANSMIT the statement
met, in the order the statements ran, as F does: e is complete with
STATUS 0 while the ON-unit runs, and 1 after.  CLOSE completes an
event still active on its file.  EVENT on a BUFFERED file (a
SEQUENTIAL file is BUFFERED unless declared UNBUFFERED) is ERROR,
ONCODE 1009, and on an event still active, ONCODE 1015.

An **EXCLUSIVE** file is a DIRECT UPDATE KEYED one whose records a
program may lock against other tasks.  SLOW-32 runs one task, so every
lock is granted at once: `READ ... NOLOCK` and `UNLOCK FILE(f)
KEY(k);` are taken and do nothing further.  Either on a file that is
not EXCLUSIVE is ERROR, ONCODE 1009.

A record is its variable's storage, byte for byte.  A structure's
layout therefore matters when the dataset is shared with other
programs (section 1.2).  A `CHARACTER(n) VARYING` variable that is not
in a structure or array is a record of its current characters, as in
PL/I (F): WRITE writes them, and READ INTO sets its length to the
record's.

## Sequential datasets

A RECORD file's dataset is a host file: its TITLE, or its name, unless
the environment's `DD_title` names another (section 2.6), as for a
stream file.  Each record is held as its length, in four bytes, most
significant first, and then its bytes, so a record is as long as the
variable written, and a file of them is for PL/I programs to share.
A file of another program's making is read as bytes, with TYPE(U)
(below).

READ INTO a variable whose size differs from the record raises RECORD,
ONCODE 21 when the variable is smaller and 22 when it is larger, and
leaves the variable as it was.

```{.pli .run}
SEQ: PROCEDURE OPTIONS(MAIN);
   DECLARE CARDS FILE RECORD,
           1 CARD,
             2 NAME   CHARACTER(10),
             2 AMOUNT PICTURE '99999V99',
             2 REST   CHARACTER(63),
           SHORT CHARACTER(40) INITIAL(''),
           MORE BIT(1) INITIAL('1'B);
   ON ENDFILE(CARDS) MORE = '0'B;
   ON RECORD(CARDS) PUT SKIP LIST('RECORD, ONCODE', ONCODE());
   OPEN FILE(CARDS) OUTPUT;
   REST = '';
   NAME = 'SMITH'; AMOUNT = 125.50;
   WRITE FILE(CARDS) FROM(CARD);
   NAME = 'JONES'; AMOUNT = 42;
   WRITE FILE(CARDS) FROM(CARD);
   CLOSE FILE(CARDS);
   OPEN FILE(CARDS) INPUT;
   READ FILE(CARDS) INTO(CARD);
   DO WHILE(MORE);
      PUT SKIP LIST(NAME, AMOUNT);
      READ FILE(CARDS) INTO(CARD);
   END;
   CLOSE FILE(CARDS);
   OPEN FILE(CARDS) INPUT;
   READ FILE(CARDS) INTO(SHORT);
   PUT SKIP LIST('SHORT IS UNCHANGED:', SHORT = '');
END SEQ;
```

```{.output}

SMITH                   0012550
JONES                   0004200
RECORD, ONCODE                      21
SHORT IS UNCHANGED:     '1'B
```

AMOUNT, a picture, is printed as its characters: `0012550`, the V
marking the point without printing one.  The 80-byte record does not
fit SHORT, so the READ raises RECORD and leaves SHORT as it was.

LOCATE, for a SEQUENTIAL OUTPUT file, gives the BASED variable new
storage of its size, sets its pointer (or SET's), and writes the
record at the file's next LOCATE, WRITE or CLOSE, so the program
fills in the fields between.  IGNORE passes over records without
reading them into anything; at the end of the dataset it raises
ENDFILE:

```{.pli .run}
LOC: PROCEDURE OPTIONS(MAIN);
   DECLARE RECS FILE RECORD,
           1 R BASED(P), 2 NAME CHARACTER(8), 2 QTY FIXED BINARY(31),
           P POINTER,
           1 IN, 2 NAME CHARACTER(8), 2 QTY FIXED BINARY(31),
           I FIXED BINARY(31),
           MORE BIT(1) INITIAL('1'B);
   OPEN FILE(RECS) OUTPUT;
   DO I = 1 TO 4;
      LOCATE R FILE(RECS);
      R.NAME = SUBSTR('ABCD', I, 1);
      R.QTY = I * 10;
   END;
   CLOSE FILE(RECS);
   ON ENDFILE(RECS) MORE = '0'B;
   OPEN FILE(RECS) INPUT;
   READ FILE(RECS) IGNORE(2);
   READ FILE(RECS) INTO(IN);
   DO WHILE(MORE);
      PUT SKIP LIST(IN.NAME, IN.QTY);
      READ FILE(RECS) INTO(IN);
   END;
END LOC;
```

```{.output}

C                                   30
D                                   40
```

pli builds a LOCATEd record in storage of its own and copies it out
when it is written, where PL/I (F) builds it in the output buffer; a
program sees no difference.

A dataset is held in storage while its file is open, read at OPEN and
written back at CLOSE, so it must fit in the program's storage
(section 2.6.2).

SYSIN declared `FILE RECORD INPUT` reads standard input's lines as
records, as cards: a line is a record without its newline, a short one
padded with blanks to 80 characters.

## Keyed datasets

A KEYED file's dataset holds each record's key before it, as the
key's length in two bytes and its characters.  INDEXED, REGIONAL(1)
and the like in ENVIRONMENT are accepted and ignored: every keyed
dataset is the same kind, kept in key order.

| Opened | Does |
|---|---|
| SEQUENTIAL OUTPUT | loads the dataset: WRITE with KEYFROM, in any order |
| SEQUENTIAL INPUT | reads it in key order; READ with KEY starts at a key |
| SEQUENTIAL UPDATE | as INPUT, with REWRITE and DELETE of the record read |
| DIRECT INPUT, DIRECT UPDATE | READ, WRITE, REWRITE and DELETE by key |
| DIRECT OUTPUT | WRITE with KEYFROM |

Keys compare as characters, the shorter padded with blanks.  KEY's
ONCODEs are PL/I (F)'s:

| ONCODE | KEY was raised because |
|---|---|
| 51 | no record has the key (a deleted one included) |
| 52 | a record has the key already |

```{.pli .run}
INDEX: PROCEDURE OPTIONS(MAIN);
   DECLARE KD FILE RECORD KEYED ENVIRONMENT(INDEXED),
           1 R,
             2 ID   FIXED BINARY(31),
             2 NAME CHARACTER(8),
           K CHARACTER(4),
           MORE BIT(1);
   ON KEY(KD) PUT SKIP LIST('KEY [' || ONKEY() || '] ONCODE',
                            ONCODE());
   OPEN FILE(KD) SEQUENTIAL OUTPUT;
   ID = 1; NAME = 'FIRST';
   WRITE FILE(KD) FROM(R) KEYFROM('AAAA');
   ID = 2; NAME = 'SECOND';
   WRITE FILE(KD) FROM(R) KEYFROM('MMMM');
   ID = 3; NAME = 'THIRD';
   WRITE FILE(KD) FROM(R) KEYFROM('GGGG');
   CLOSE FILE(KD);
   OPEN FILE(KD) DIRECT UPDATE;
   ID = 4; NAME = 'FOURTH';
   WRITE FILE(KD) FROM(R) KEYFROM('GGGG');
   READ FILE(KD) INTO(R) KEY('MMMM');
   NAME = 'CHANGED';
   REWRITE FILE(KD) FROM(R) KEY('MMMM');
   DELETE FILE(KD) KEY('AAAA');
   CLOSE FILE(KD);
   MORE = '1'B;
   ON ENDFILE(KD) MORE = '0'B;
   OPEN FILE(KD) SEQUENTIAL INPUT;
   READ FILE(KD) INTO(R) KEYTO(K);
   DO WHILE(MORE);
      PUT SKIP LIST(K, ID, NAME);
      READ FILE(KD) INTO(R) KEYTO(K);
   END;
   CLOSE FILE(KD);
END INDEX;
```

```{.output}

KEY [GGGG] ONCODE                   52
GGGG                                 3          THIRD
MMMM                                 2          CHANGED
```

The load's third WRITE is out of key order, which an ISAM data set
on MVS refuses (KEY, ONCODE 53); here it is taken, and the dataset
keeps the keys in order.  The DIRECT WRITE of GGGG then finds the key
there already, the REWRITE changes MMMM, and the DELETE removes AAAA,
which the sequential read no longer finds.

A REGIONAL(1) program's region numbers are keys like any other, and
keys compare as characters: `'2'` and `' 2 '` are different keys, so
write them alike, from one PICTURE or one conversion.  There are no
dummy records.  A region never written is no record, and a READ of it
raises KEY, ONCODE 51, where on MVS it returns a dummy:

```{.pli .run}
REGION: PROCEDURE OPTIONS(MAIN);
   DECLARE RG FILE RECORD KEYED ENVIRONMENT(REGIONAL(1)),
           REC CHARACTER(10),
           K CHARACTER(8);
   ON KEY(RG) PUT SKIP LIST('KEY [' || ONKEY() || ']', ONCODE());
   OPEN FILE(RG) DIRECT OUTPUT;
   REC = 'SEVEN';
   WRITE FILE(RG) FROM(REC) KEYFROM('7');
   REC = 'TWO';
   WRITE FILE(RG) FROM(REC) KEYFROM('2');
   CLOSE FILE(RG);
   OPEN FILE(RG) SEQUENTIAL INPUT;
   READ FILE(RG) INTO(REC) KEYTO(K);
   PUT SKIP LIST(REC, '[' || K || ']');
   CLOSE FILE(RG);
   OPEN FILE(RG) DIRECT INPUT;
   READ FILE(RG) INTO(REC) KEY('7');
   PUT SKIP LIST(REC);
   READ FILE(RG) INTO(REC) KEY('3');
   CLOSE FILE(RG);
END REGION;
```

```{.output}

TWO                     [2       ]
SEVEN
KEY [3]                             51
```

KEYTO pads the key with blanks to its variable, where MVS's REGIONAL(1)
gives the region's number right-aligned.  MVS's VSAM clusters have no
counterpart here.

## Files of bytes

A file declared `ENVIRONMENT(TYPE(U))`, IBM's PL/I for Windows', has
no records: it is the host file's bytes.  OPEN and CLOSE are its only
statements.  `FILEREAD(f, p, n)` reads up to n bytes, from where the
file stands, into the storage at the pointer p, and returns how many
it read; `FILEWRITE(f, p, n)` writes n bytes from p.  This is the way
to read and write files other programs make:

```{.pli .run}
RAW: PROCEDURE OPTIONS(MAIN);
   DECLARE F FILE ENVIRONMENT(TYPE(U)), BUF CHARACTER(16),
           N FIXED BINARY(31);
   BUF = 'BYTES!';
   OPEN FILE(F) OUTPUT TITLE('RAWFILE');
   N = FILEWRITE(F, ADDR(BUF), 6);
   CLOSE FILE(F);
   OPEN FILE(F) INPUT TITLE('RAWFILE');
   BUF = '';
   N = FILEREAD(F, ADDR(BUF), 16);
   PUT LIST(N, SUBSTR(BUF, 1, N));
END RAW;
```

```{.output}
             6          BYTES!
```

The file RAWFILE is the six bytes `BYTES!`, nothing more.

## Sorting

PL/I (F)'s sort interface, IHESRTA to IHESRTD, and the later
compilers' PLISRTA to PLISRTD, sort records by OS/360 Sort/Merge's
SORT and RECORD statements:

| Entry | The records come from | and go to |
|---|---|---|
| `IHESRTA`, `PLISRTA` | the dataset at SORTIN | the dataset at SORTOUT |
| `IHESRTB`, `PLISRTB` | an E15 procedure | SORTOUT |
| `IHESRTC`, `PLISRTC` | SORTIN | an E35 procedure |
| `IHESRTD`, `PLISRTD` | E15 | E35 |

The arguments are the SORT statement, the RECORD statement, the
storage the sort may use, the return code's variable (0, or 16 when
the sort failed), and then the exits, E15 before E35.  The IHESRT
names are declared ENTRY; the PLISRT names, with PLIRETC, BUILTIN.
E15 returns a record at a time, and sets the return code 12 (by
IHESARC or PLIRETC) to pass it, or 8 at the end; E35 is passed the
records in order, and sets 4 for the next or 8 to stop:

```{.pli .run status="4"}
SORTS: PROCEDURE OPTIONS(MAIN);
   DECLARE (PLISRTD, PLIRETC) BUILTIN,
           RC FIXED BINARY(31), N FIXED BINARY(31) INITIAL(0),
           FRUIT(4) CHARACTER(6) INITIAL('PEAR', 'APPLE', 'FIG',
                                         'KIWI');
   CALL PLISRTD(' SORT FIELDS=(1,6,CH,A) ',
                ' RECORD TYPE=F,LENGTH=(6) ', 30000, RC, E15, E35);
   PUT SKIP LIST('RC', RC);
E15: PROCEDURE RETURNS(CHARACTER(6));
   N = N + 1;
   IF N > 4 THEN DO; CALL PLIRETC(8); RETURN(''); END;
   CALL PLIRETC(12);
   RETURN(FRUIT(N));
END E15;
E35: PROCEDURE(R);
   DECLARE R CHARACTER(6);
   PUT SKIP LIST(R);
   CALL PLIRETC(4);
END E35;
END SORTS;
```

```{.output}

APPLE
FIG
KIWI
PEAR
RC                                   0
```

pli's run time sorts the records itself, in storage, as Sort/Merge
orders them: CH, BI, FI, PD, ZD and FL fields, ascending or descending, at
most 64; records with equal keys stay in the order they came
(EQUALS); FIELDS=COPY, SKIPREC, and SIZE or FILSZ are taken.  No
sort program or work files are needed, only SORTIN and SORTOUT where
the entry uses them, record datasets named as any title is (named with the prefix argument of
PLISRTA to PLISRTD when one is given: it takes the place of `SO`, so `PA` makes PARTIN and PARTOUT).
A V record's field positions count its four bytes of length, as
Sort/Merge counts them.  The sort's messages go to standard error.

The exits' codes are the program's own return code, PLIRETC's: the
example ends with exit status 4, the last code E35 set.  `CALL
PLIRETC(0)` after the sort ends it with 0.
