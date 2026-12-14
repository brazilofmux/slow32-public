# Appendix B: Reserved Words

A reserved word is part of the language and cannot name a data item,
an index, a file, a paragraph or section, or anything SPECIAL-NAMES
names.  s32-cobc refuses one used so, saying which word it is:

```
'fd' is a reserved word and cannot name a data item
```

## COBOL 85

COBOL 85's 348 reserved words are reserved in every edition:

```
ACCEPT                  EOP                     PROCEED
ACCESS                  EQUAL                   PROGRAM
ADD                     ERROR                   PROGRAM-ID
ADVANCING               ESI                     PURGE
AFTER                   EVALUATE                QUEUE
ALL                     EVERY                   QUOTE
ALPHABET                EXCEPTION               QUOTES
ALPHABETIC              EXIT                    RANDOM
ALPHABETIC-LOWER        EXTEND                  RD
ALPHABETIC-UPPER        EXTERNAL                READ
ALPHANUMERIC            FALSE                   RECEIVE
ALPHANUMERIC-EDITED     FD                      RECORD
ALSO                    FILE                    RECORDS
ALTER                   FILE-CONTROL            REDEFINES
ALTERNATE               FILLER                  REEL
AND                     FINAL                   REFERENCE
ANY                     FIRST                   REFERENCES
ARE                     FOOTING                 RELATIVE
AREA                    FOR                     RELEASE
AREAS                   FROM                    REMAINDER
ASCENDING               FUNCTION                REMOVAL
ASSIGN                  GENERATE                RENAMES
AT                      GIVING                  REPLACE
AUTHOR                  GLOBAL                  REPLACING
BEFORE                  GO                      REPORT
BINARY                  GREATER                 REPORTING
BINARY-SEQUENTIAL       GROUP                   REPORTS
BLANK                   HEADING                 RERUN
BLOCK                   HIGH-VALUE              RESERVE
BOTTOM                  HIGH-VALUES             RESERVED
BY                      I-O                     RESET
CALL                    I-O-CONTROL             RETURN
CANCEL                  IDENTIFICATION          REVERSED
CD                      IF                      REWIND
CF                      IN                      REWRITE
CH                      INDEX                   RF
CHARACTER               INDEXED                 RH
CHARACTERS              INDICATE                RIGHT
CLASS                   INITIAL                 ROUNDED
CLOCK-UNITS             INITIALIZE              RUN
CLOSE                   INITIATE                SAME
COBOL                   INPUT                   SD
CODE                    INPUT-OUTPUT            SEARCH
CODE-SET                INSPECT                 SECTION
COLLATING               INSTALLATION            SECURITY
COLUMN                  INTERNAL                SEGMENT
COMMA                   INTO                    SEGMENT-LIMIT
COMMON                  INVALID                 SELECT
COMMUNICATION           IS                      SEND
COMP                    JUST                    SENTENCE
COMPUTATIONAL           JUSTIFIED               SEPARATE
COMPUTE                 KEY                     SEQUENCE
CONFIGURATION           LABEL                   SEQUENTIAL
CONTAINS                LAST                    SET
CONTENT                 LEADING                 SIGN
CONTINUE                LEFT                    SIZE
CONTROL                 LENGTH                  SORT
CONTROLS                LESS                    SORT-MERGE
CONVERTING              LIMIT                   SOURCE
COPY                    LIMITS                  SOURCE-COMPUTER
CORR                    LINAGE                  SPACE
CORRESPONDING           LINAGE-COUNTER          SPACES
COUNT                   LINE                    SPECIAL-NAMES
CURRENCY                LINE-COUNTER            STANDARD
DATA                    LINE-SEQUENTIAL         STANDARD-1
DATE                    LINES                   STANDARD-2
DATE-COMPILED           LINKAGE                 START
DATE-WRITTEN            LOCK                    STATUS
DAY                     LOW-VALUE               STOP
DAY-OF-WEEK             LOW-VALUES              STRING
DE                      MEMORY                  SUB-QUEUE-1
DEBUG-ITEM              MERGE                   SUB-QUEUE-2
DEBUGGING               MESSAGE                 SUB-QUEUE-3
DECIMAL-POINT           MODE                    SUBTRACT
DECLARATIVES            MODULES                 SUM
DELETE                  MOVE                    SUPPRESS
DELIMITED               MULTIPLE                SYMBOLIC
DELIMITER               MULTIPLY                SYNC
DEPENDING               NATIVE                  SYNCHRONIZED
DESCENDING              NEGATIVE                TABLE
DESTINATION             NEXT                    TALLYING
DETAIL                  NO                      TAPE
DISABLE                 NOT                     TERMINAL
DISPLAY                 NUMBER                  TERMINATE
DIVIDE                  NUMERIC                 TEST
DIVISION                NUMERIC-EDITED          TEXT
DOWN                    OBJECT-COMPUTER         THAN
DUPLICATES              OCCURS                  THEN
DYNAMIC                 OF                      THROUGH
EGI                     OFF                     THRU
ELSE                    OMITTED                 TIME
EMI                     ON                      TIMES
ENABLE                  OPEN                    TO
END                     OPTIONAL                TOP
END-ADD                 OR                      TRAILING
END-CALL                ORDER                   TRUE
END-COMPUTE             ORGANIZATION            TYPE
END-DELETE              OTHER                   UNIT
END-DIVIDE              OUTPUT                  UNSTRING
END-EVALUATE            OVERFLOW                UNTIL
END-IF                  PACKED-DECIMAL          UP
END-MULTIPLY            PADDING                 UPON
END-OF-PAGE             PAGE                    USAGE
END-PERFORM             PAGE-COUNTER            USE
END-READ                PERFORM                 USING
END-RECEIVE             PF                      VALUE
END-RETURN              PH                      VALUES
END-REWRITE             PIC                     VARYING
END-SEARCH              PICTURE                 WHEN
END-START               PLUS                    WITH
END-STRING              POINTER                 WORDS
END-SUBTRACT            POSITION                WORKING-STORAGE
END-UNSTRING            POSITIVE                WRITE
END-WRITE               PRINTING                ZERO
ENTER                   PROCEDURE               ZEROES
ENVIRONMENT             PROCEDURES              ZEROS
```

`CLASS`, `OTHER`, `TRUE`, `FALSE` and `ANY` were reserved in 1985,
after COBOL 74 programs had used them as names; such programs still
compile, and `-warn-74` names each use (behavior point BP-N1).

## COBOL 2002

Under `-std=2002` and later, the 83 words COBOL 2002 added are
reserved as well:

```
ACTIVE-CLASS            END-ACCEPT              OBJECT-REFERENCE
ADDRESS                 END-DISPLAY             OPTIONS
ALIGNED                 EO                      OVERRIDE
ALLOCATE                EXCEPTION-OBJECT        PRESENT
ANYCASE                 FACTORY                 PROGRAM-POINTER
AS                      FLOAT-EXTENDED          PROPERTY
B-AND                   FLOAT-LONG              PROTOTYPE
B-NOT                   FLOAT-SHORT             RAISE
B-OR                    FORMAT                  RAISING
B-XOR                   FREE                    REPOSITORY
BASED                   FUNCTION-ID             RESUME
BINARY-CHAR             GET                     RETRY
BINARY-DOUBLE           GOBACK                  RETURNING
BINARY-LONG             GROUP-USAGE             SCREEN
BINARY-SHORT            INHERITS                SELF
BIT                     INTERFACE               SHARING
BOOLEAN                 INTERFACE-ID            SOURCES
CLASS-ID                INVOKE                  SUPER
COL                     LOCAL-STORAGE           SYSTEM-DEFAULT
COLS                    LOCALE                  TYPEDEF
COLUMNS                 METHOD                  UNIVERSAL
CONDITION               METHOD-ID               UNLOCK
CONSTANT                MINUS                   USER-DEFAULT
CRT                     NATIONAL                VAL-STATUS
CURSOR                  NATIONAL-EDITED         VALID
DATA-POINTER            NESTED                  VALIDATE
DEFAULT                 NULL                    VALIDATE-STATUS
EC                      OBJECT
```

Under `-std=85` they are ordinary words, so a COBOL 85 program that
uses one as a name compiles as it did.  COBOL 2002 also dropped some
words from the list, among them `AUTHOR`, `LABEL` and `WORDS`; they
stay reserved here in every edition.

## COBOL 2014 and 2023

Under `-std=2014` and later, these words of COBOL 2014 are reserved:

```
FARTHEST-FROM-ZERO      FLOAT-DECIMAL-34        FUNCTION-POINTER
FLOAT-BINARY-32         FLOAT-INFINITY          IN-ARITHMETIC-RANGE
FLOAT-BINARY-64         FLOAT-NOT-A-NUMBER      NEAREST-TO-ZERO
FLOAT-BINARY-128        FLOAT-NOT-A-NUMBER-QUIET
FLOAT-DECIMAL-16        FLOAT-NOT-A-NUMBER-SIGNALING
```

and under `-std=2023`, these of COBOL 2023:

```
B-SHIFT-L               END-RECEIVE             RECEIVE
B-SHIFT-LC              END-SEND                ROLLBACK
B-SHIFT-R               EXCLUSIVE-OR            SEND
B-SHIFT-RC              FINALLY                 XOR
COMMIT                  LOCATION
EDITING                 MESSAGE-TAG
```

## Function names

Intrinsic function names are not reserved: a program may name an item
`MAX` or `MEAN`.  When the REPOSITORY says `FUNCTION ALL INTRINSIC`,
so that functions are called without the word `FUNCTION`, their names
can name nothing else.

## Changing the reserved words

COBOL 2023's `>>COBOL-WORDS` directive (`-std=2023`) changes the
reserved words for the rest of a compilation unit.  Its operands are
literals:

| Directive | Effect |
|---|---|
| `>>COBOL-WORDS EQUATE "word" WITH "synonym"` | the synonym means the reserved word |
| `>>COBOL-WORDS UNDEFINE "word"` | the reserved word is an ordinary word |
| `>>COBOL-WORDS SUBSTITUTE "word" BY "other"` | `other` takes the word's place, which becomes ordinary |
| `>>COBOL-WORDS RESERVE "word"` | the word is reserved, and can name nothing |

```{.cobol .run opts="-std=2023"}
       >>COBOL-WORDS UNDEFINE "AUTHOR"
       IDENTIFICATION DIVISION.
       PROGRAM-ID. WORDS-CHANGED.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  AUTHOR              PIC X(3) VALUE "ADA".
       PROCEDURE DIVISION.
           DISPLAY "BY " AUTHOR.
           STOP RUN.
```

```{.output}
BY ADA
```
