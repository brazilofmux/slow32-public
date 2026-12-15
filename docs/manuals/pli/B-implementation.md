# Appendix B: What the Standard Leaves to pli {-}

Subset G, section 1.5.2, lists 48 features each implementation defines
for itself, and requires the implementation to say how.  This appendix
says how pli defines each, by the standard's number, with the section
of this book that has more.  Where pli370 answers differently for
System/370, the table says so.

## The program and its names {-}

| G 1.5.2 | Feature | In pli |
|---|---|---|
| 1 | Limits on constructs and addresses | Appendix A.  A name is any length; an array has at most 15 dimensions; an address is 32 bits, and a program's memory is its executable's size, 256 MB at least and 2 GB at most |
| 2 | Case of names | lower-case letters outside strings are taken as upper case: `abc` and `ABC` are one name (3.1) |
| 3 | External names | an external procedure, a package's exported one and an EXTERNAL variable link by their names, upper case, any length.  An internal procedure is `HOST.NAME`, local to its object.  An EXTERNAL variable that no compilation initializes is a common symbol.  pli370 maps a name past 8 characters to `#` and seven characters of its hash (2.2) |
| 4 | The datasets a program is given | the host's files, named by titles or `DD_` variables, and standard input and output as SYSIN and SYSPRINT (9.6, 14.5) |
| 5 | The procedure a program begins with | the external procedure with `OPTIONS(MAIN)`.  Its one parameter, if it has one, is the program's arguments joined by blanks, IBM's PARM (2.6.1) |
| 6 | ENVIRONMENT | any parenthesized list is taken.  `TYPE(U)` makes a file of bytes (10.4); another TYPE is warned of and ignored, and every other option is ignored, as the mainframe's |
| 7 | OPTIONS | on a PROCEDURE, MAIN; another option is warned of and ignored.  On a declaration, IBM's ASSEMBLER, INTER and RETCODE are refused: they are MVS's linkage, which pli370 takes (1.6) |
| 8 | Agreement of ENVIRONMENT and OPTIONS between declarations | not checked: each declaration applies where it is written |
| 9 | The name in `%INCLUDE` | an identifier, looked for beside the including file as NAME, NAME.pli, name.pli, NAME.inc and name.inc; or a string, a path from there.  Nested to 16 deep (13.1) |

## Characters {-}

| G 1.5.2 | Feature | In pli |
|---|---|---|
| 13 | Extralingual characters | `$`, `#` and `@` are letters.  NOT is also `~` and `¬`, OR also `!` and `¦` (3.1) |
| 14 | Collating sequence and character codes | ASCII; pli370's are EBCDIC.  ISOCHAR(c, r) is the byte c×16+r, ISO 8859-1's character there: ISOCHAR(0, 10) is line feed (12.5) |
| 15 | The characters a program is written in | ASCII, with `¬` and `¦` also taken in UTF-8.  A string holds any bytes (3.1) |
| 16 | Currency, digit and sign symbols in pictures | the currency symbol is `$`; the digits, signs and other picture characters are ASCII's (4.2) |

## Arithmetic {-}

| G 1.5.2 | Feature | In pli |
|---|---|---|
| 17 | Default precisions | FIXED BINARY(15), FIXED DECIMAL(5,0), FLOAT BINARY(21), FLOAT DECIMAL(6), PL/I (F)'s (1.1) |
| 18 | Maximum precisions | FIXED BINARY 31, FIXED DECIMAL 15, FLOAT BINARY 53, FLOAT DECIMAL 16, PL/I (F)'s |
| 19 | The integer type of LENGTH, INDEX and the like | FIXED BINARY(31) |
| 20 | Accuracy and range of floating point | IEEE single for FLOAT BINARY up to 21 and FLOAT DECIMAL up to 6, double past them; pli370's are hexadecimal.  Arithmetic at the result's size, the mathematical built-ins in double (1.5) |
| 21 | ROUND of a float | rounded to n digits of the argument's base, to nearest: bits for FLOAT BINARY, decimal digits (at most 17) for FLOAT DECIMAL.  The result's precision is the smaller of n and the argument's |
| 22 | Numeric conversion | to FIXED, truncated toward zero; to FLOAT, rounded to nearest; to decimal digits for output, rounded (1.5, 6.3) |
| 23 | Digits in an edited float's exponent | two, three when the exponent needs it |
| 24 | MAXVAL, MINVAL, EPSILON and RADIX | the IEEE format's: for single, 3.402823E+38, 1.175494E-38, 1.192093E-07 and 2; for double, 1.797693134862316E+308, 2.225073858507201E-308, 2.220446049250313E-16 and 2.  pli370's base is 16 (12.8) |
| 25 | EXPONENT | base 2: EXPONENT(x) is e with 2\*\*(e-1) ≤ ABS(x) < 2\*\*e, and 0 for 0.  As a pseudo-variable it keeps x's fraction and sets the exponent, OVERFLOW or UNDERFLOW past what x's precision holds.  pli370's base is 16 |
| 48 | Digits in F editing | at most 15, FIXED DECIMAL's |

ROUND counts digits in the argument's base: five bits of e are 2.75,
which its precision, FLOAT BINARY(5), shows in two decimal digits.  A
conversion to FIXED truncates, and one to FLOAT rounds once:

```{.pli .body .run}
   DECLARE X FLOAT BINARY(53), Y FLOAT DECIMAL(16);
   DECLARE D FIXED DECIMAL(7,2), I FIXED BINARY(31);
   X = 2.71828182845904E0;
   Y = X;
   PUT SKIP LIST(ROUND(X, 5), ROUND(Y, 5), ROUND(-Y, 3));
   D = 0.07;
   X = D;
   I = -X * 100 + 0.5;
   PUT SKIP LIST(X, I);
```

```{.output}

 2.8E+00                 2.7183E+00             -2.72E+00
 7.000000000000001E-02              -6
```

## Strings and storage {-}

| G 1.5.2 | Feature | In pli |
|---|---|---|
| 10, 11 | UNSPEC | a variable's storage as it is in memory, from its first byte's high-order bit; a word's low-order byte comes first (pli370's are big-endian).  A bit string is its own bits; a VARYING string is its two bytes of length and its current characters (12.5) |
| 12 | Lengths of TIME and DATETIME | TIME is hhmmssttt, 9 characters; DATETIME yyyymmddhhmmssttt, 17 (12.12) |
| 26 | Default AREA size | 1000 bytes, PL/I (F)'s |
| 27 | An AREA passed as a dummy argument | the parameter's size.  An AREA(\*) parameter given EMPTY() gets an area of 0 bytes, which holds nothing; an AREA variable is passed itself, not a dummy |
| 28 | Use of an AREA's size | an AREA(n) is a word of n, a word of the bytes in use, and n bytes.  ALLOCATE IN takes word-aligned bytes in turn and FREE IN gives back only the last; AREA is raised when the bytes are gone (4.4) |

## Conditions {-}

| G 1.5.2 | Feature | In pli |
|---|---|---|
| 29 | What SNAP writes | a line before the ON-unit is entered: `pli: COND SNAP at line N (ONCODE c)` (8.3) |
| 30 | The system action's comment | a line on standard error, `pli: COND condition raised at line N (ONCODE c)`, with a detail after it for some (8.6) |
| 31 | ONCODE's values | PL/I (F)'s (8.5, 14.3) |
| 32 | The system action for STORAGE | as for ERROR |
| 33 | The system action for ERROR | the comment, then FINISH, then exit status 1.  ERROR raised by another condition's system action adds no comment of its own (2.6.3) |

## Files {-}

| G 1.5.2 | Feature | In pli |
|---|---|---|
| 34 | When TRANSMIT is raised | never.  A record dataset is read whole at OPEN, where one that cannot be read raises UNDEFINEDFILE (ONCODE 84), and written whole at CLOSE |
| 35 | When KEY is raised | ONCODE 51 when READ, REWRITE or DELETE names a key no record has; 52 when WRITE gives a key a record has already (10.3) |
| 36, 37 | RECORD on WRITE and REWRITE | never: a record is as long as the variable written |
| 38 | A dataset on the host | a stream file is text.  A record dataset is each record's length in four bytes, most significant first, then its bytes; a keyed one has each record's key first, two bytes of length and the characters (10.1) |
| 39 | A record's size | its variable's storage; a scalar VARYING string's record is its current characters (10.2) |
| 40 | A key's length | the KEYFROM string's own, up to 32,767 characters.  Keys compare as characters, the shorter padded with blanks (10.3) |
| 41 | Stream control items | a line end is a newline, a page end a form feed, and SKIP(0) a carriage return.  On input a carriage return before a newline is dropped |
| 42 | Which dataset OPEN finds | the title, TITLE's or else the file's name, names a host file, unless the environment variable `DD_title` is set, which names it instead.  SYSPRINT and SYSIN without a TITLE are standard output and input (9.6) |
| 43 | A title's length | 255 characters |
| 44 | Default LINESIZE | 120 |
| 45 | Default PAGESIZE | 60 |
| 46 | Default tab positions | 1, 25, 49, 73, 97 and 121, PL/I (F)'s with column 1 first (9.2) |
| 47 | Order of a KEYED SEQUENTIAL file | the keys' order: a keyed dataset is kept sorted (10.3) |
