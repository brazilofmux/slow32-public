# Oracles

cobc370's rule, reused: the standard is authority; an implementation
is an oracle; when they disagree, the text wins and the expected
output is corrected by hand. GnuCOBOL is not authoritative
everywhere. cobc370 found it wrong on `PERFORM … AFTER` reset
order (it follows 85, which was the *other* standard), on ODO
receivers, on DISPLAY of signed DISPLAY items, and on a long list
of Report Writer page rules.

Here GnuCOBOL is usually following 85, which is this compiler's
standard. It is still not the text.

## Where the oracle lives now (2026-08-30)

GnuCOBOL is uninstalled from every host. The harness reaches it
through two container images, `gnucobol:4.0-builder` (`cobc`) and
`gnucobol:4.0-runtime` (runs the built program), under podman or
docker, with the slow-32 tree bind-mounted at its own absolute path
so the same command lines work on both sides. The work directory is
under `cobol/out/` for that reason (`/tmp` is not shareable with a
podman machine on macOS). About 0.2 s per container launch; the
whole harness takes ~11 s. If neither an image nor a host `cobc` is
found the harness says so on its last line -- `NO ORACLE` -- rather
than passing quietly on `.expected` alone.

## The GnuCOBOL that made the oracles

Two images, each recording its own provenance in
`/usr/local/share/gnucobol/SOURCE` (built by ~/builder, 2026-10-08;
before that day the "4.0" oracle was trunk r5627 (last changed
2025-12-08), which Simon Sobisch rightly asked us to say):

- `gnucobol:4.0-builder` / `-runtime`: **GnuCOBOL 4.0-early-dev, trunk
  r5725 (2026-10-05)**, with one local patch, a NULL guard in
  `libcob/common.c` before `memcmp(p + 1, "bin"/"lib")`.  The harness's
  default (`ORACLE_TAG=4.0`).
- `gnucobol:3.3-builder` / `-runtime`: **GnuCOBOL 3.3-dev, the 3.x branch
  at r5729 (2026-10-06)**, no patches.  `ORACLE_TAG=3.3 tests/run-tests.sh`
  runs the whole harness against it.

Both are `cobc` under Alpine (aarch64 here, amd64 on the fleet), configured
`--with-indexed=db --with-json=cjson`.  The second oracle, gcobol, is
`gcobol:15` by default and `GCOBOL_IMAGE=gcobol:17` names GCC 17's, the
line upstream backports COBOL fixes to (Simon's advice, 2026-10-08);
that image is amd64 and runs natively on kagura.

`cobc (GnuCOBOL) 4.0-early-dev.0`, invoked by majesty as

    cobc -free -O3 -m -fimplicit-init -I../copy

**No `-std` flag.** Every `.prn` in `reports_cobol/` is default-dialect
output, not `-std=cobol85` output. So the rule below — `-std=cobol85`
on oracle compiles — applies to *portable* unit tests. For the majesty
gate the oracle is the `.prn` file itself, produced under majesty's
own flags; a recompiled oracle for a majesty program must use those
same flags, or the comparison is against something majesty never ran.
`-m` builds a module and `-fimplicit-init` initialises it on load;
both are about `cobcrun -M MAJESTY`, not about the language.

This is the same 4.0 trunk line in which cobc370 found GnuCOBOL
**comparing a signed `COMP-3` item against a literal wrongly** for
some widths (12, 15 and 18 digits; `DIFFERENTIAL-TESTING.md`, "When
the oracle is the one that is wrong"). Majesty amounts are `S9(9)V99`
— eleven digits — and not affected, but a test that widens a packed
item must know the oracle can be wrong there.

## Authority

- **ANSI X3.23-1985** (and the 1989 intrinsic-function amendment,
  where we claim it). The full text is public: it was adopted for
  federal use as **FIPS PUB 21-2**, which carries the standard entire
  (824 pages, searchable), and NIST still hosts it --
  <https://nvlpubs.nist.gov/nistpubs/Legacy/FIPS/fipspub21-2.pdf>.
  Cite it by the standard's own page numbers (VII-54 is Sequential
  I-O, the WRITE statement). The 1974 text is FIPS PUB 21-1 at the
  same place, which is where cobc370 reads its standard. **FIPS PUB
  21-3** is the full text of ANSI X3.23a-1989, the Intrinsic Function
  Module (88 pages): `fipspub21-3.pdf`, same place. FIPS 21-4 (1995) is
  a 12-page adoption notice only; the 1993 corrections amendment
  (X3.23b-1993) is not public, and neither is any later standard
  (2002, 2014, 2023 are sold, the INCITS adoptions on the ANSI
  webstore). Licensed copies of all of them are held outside the tree
  since 2026-09-28: X3.23b-1993 (bundled in ANSI INCITS 23-1985
  (R2001)), 1989:2002 with its two 2006 corrigenda, 1989:2014, and
  1989:2023. Cite them by clause and page, never quote at length.
  Found 2026-09-27, before which rulings
  here rested on the NIST cases and GnuCOBOL with the text cited from
  knowledge.
- Implementor modules (LINE SEQUENTIAL, SCREEN SECTION, COMP-5)
  have no ISO text in 1985. LINE SEQUENTIAL and SCREEN SECTION do in
  ISO/IEC 1989:2023 (held outside the tree; SCREEN SECTION is already
  in 2002, LINE SEQUENTIAL arrives in 2023; COMP-5 is still absent), which makes 2023 a second source for them --
  cited by clause, never quoted at length. GnuCOBOL's behaviour plus a note in
  [dialect.md](dialect.md) is the spec, until we write a tighter
  one. Divergences from GnuCOBOL on those modules are product
  decisions and must be listed.

## Oracles

| class | oracle | notes |
|---|---|---|
| Majesty reports, same source | current `~/majesty/reports_cobol/*.prn` | byte-identical is v1 done. A positional byte diff is valid here because both sides are `\n`-terminated line-sequential print files with no CR/FF/trailing blanks (measured) — unlike cobc370's ASA case, where two compilers encoded identical spacing differently and only `batch-compare` was fair. If the 85 text disagrees with a `.prn`, stop and decide; do not silently "fix" the report. |
| Majesty reports, cross-stack | `~/majesty/tests/compare_reports.sh` | normalised data-content parity against C++ (and dBase). Not byte-identical by design. The check that outlives any formatting decision. |
| Portable 85 programs | GnuCOBOL `-std=cobol85` | default for unit tests |
| Report Writer fit / LINE-COUNTER | 85 text first | GnuCOBOL's RW was a bad oracle for cobc370; for majesty v1 the *output files* are still the gate, because those files are the product. A new RW test that is not a majesty report should be derived from the text. |
| Sequential V / RDW | tapemgr + cobc370 `tests/vrec` files | framing, not language |
| Indexed default path | GnuCOBOL indexed files **only where they agree**, plus a read-back of our own | GnuCOBOL's indexed implementation is not VSAM and not DBF. Status `02` on duplicates: cobc370 followed the standard against GnuCOBOL. Same reflex here. |
| SCREEN SECTION | GnuCOBOL on a real tty, plus dBase Stage 4 behaviour where they overlap | no ISO text |
| CCVS-85 | NIST CCVS-85 via GnuCOBOL's extracted modules | a **histogram of missing features**, as `cobc370/bin/cobc-ccvs` does, not a v1 score. Later, a pass/fail suite for NC/SQ/IC. |

## Documented divergences from GnuCOBOL

Where the 85 text and GnuCOBOL disagree, the `.expected` file carries
the text's answer and a `.oracle-expected` file beside it carries
GnuCOBOL's, so the harness still checks both (it reports "oracle
agrees with its documented divergence").

| test | statement | text | GnuCOBOL 4.0-early-dev (trunk r5725; "Recheck" below says where 3.3-dev r5729 differs) |
|---|---|---|---|
| `fixed/indexed` | `REWRITE` of an absent key, ACCESS DYNAMIC | status **23** (record not found; 21 is the *sequential-access* sequence error) | 21 |
| `free/vrec` | `WRITE` with `DEPENDING ON` past `RECORD IS VARYING ... TO n` | status **44**, nothing written | clamps to n, status 00 |
| (not a test) | mode-V bytes on disk | IBM RDW: length includes the 4-byte header, then two zero bytes -- tapemgr's and cobc370's | length excludes the header |
| `free/syncocc` | a table element of `PIC X` and `S9(9) COMP SYNC` that starts at offset 1 | the binary items at 4, 12, 20 of the record, the clause applying to each occurrence (2023 13.18.55.4 rule 8a) | at 5, 13, 21: aligned within the element |
| `free/fncollate` | `FUNCTION CHAR(27)`, the position `"." ALSO "*"` gives two characters | `.`, the first defined for the position (2023 15.15.4 rule 2) | `*` |
| `free/interwide` | `MULTIPLY x BY x y`, x 12.5 and y 3 | y is **37.50**: the multiplier is taken once (the 1985 text's own expansion of `MULTIPLY a(i) BY i, a(i)`) | 468.75, the new x |
| `free/pscalesize` | the size of a `9(2)P(3) COMP` item | **2** (the 1985 binary sizes here start at two) | 1 |
| `free/alledit` | `MOVE ALL "AB"` to a `XX/XX` item | **AB/AB**, the repeated literal edited as any sender | ABABA |
| `free/altkey` | READ under an alternate key WITH DUPLICATES, the next record having the same key | status **02** on that READ, whether it followed a START, a random READ or a READ NEXT (4.5.4: "equal to the value of that same key in the next record") | 02 only when the READ NEXT followed another READ NEXT |
| `free/nestuse` (no oracle) | a containing program's `USE GLOBAL` procedure invoked for a contained program's I/O | runs, control returns after the statement (X3.23 USE general rules; NIST IC233A/IC234A agree) | 4.0-early-dev hangs after the procedure; the harness now times every oracle run out at 60 s |
| `free/picmix` | `MOVE 12300 TO` an item `PICTURE ZZZPP`; `45678` likewise, moved back to `9(5)` | `123`; `456` and `45600` (X3.23 5.3.9: P scaling positions, the stored digits the high ones) | `  1`; `  4` and `00400` -- 4.0-early-dev scales by the P count twice |
| `free/numalnum` (oracle refuses it) | a non-integer numeric item MOVEd to an alphanumeric item | the digits as stored (what NIST NC105A/NC114M/NC124A test for) | 4.0-early-dev with its default configuration refuses the MOVE ("invalid MOVE statement"), though it runs the NIST programs under their own configuration |
| `free/notrunc` | an arithmetic result below zero stored into an unsigned COMP-5 item (`SUBTRACT 5 FROM u5` holding 3) | the **magnitude**, 2 (the 85 rule for an unsigned receiver, the same one both agree on for MOVE) | 4294967294, the value modulo 2^32 -- but only in place: `SUBTRACT s9 FROM u5 GIVING u5` with the same operands gives 5. A native-binary fast path showing through, not a rule |
| `2014/zerolen` | `DISPLAY "[" "" "]"`, `FUNCTION LENGTH("")`, `"" & "ab" & ""` | a zero-length literal has length 0 and DISPLAY transfers nothing for it (2014; 2023 8.3.3.4.2 rule 3, 14.9.11.4 rule 1): `[]`, `0`, `[ab]` | `""` is one SPACE ("a SPACE will be assumed", a warning): `[ ]`, `1`, `[ ab ]` |
| the same | `FUNCTION LENGTH(x(2:n))` with n = 0 under `>>REF-MOD-ZERO-LENGTH ON` | 0 (8.5.4 item 9) | 5: the computed zero taken as an omitted length, to the end of the item (its `x(2:i)` from 0 to 3 prints `[][b][bc][bcd]` as the text says, though; and a written `x(3:0)` it refuses under the directive) |
| the same | `STRING "ab" DELIMITED BY x(1:n) "e" DELIMITED BY SIZE`, `UNSTRING x DELIMITED BY x(1:n) OR "d"` with the part zero-length | a zero-length delimiter item: the whole source transferred (14.9.43.4 rule 3c); that delimiter ignored (14.9.48.4 rule 9): `[abe*****]`, `[abc][e  ]` | the empty delimiter matches at the first position: `[e*******]`, `[   ][   ]` |
| `2014/dtformat` | `FORMATTED-TIME("hhmmss.ss", 45296.5)` | `12345650`: the decimal separator is not in the data of a basic fractional time format (2023 15.3.3.2; the note under 15.3.3.6.1 reads "1014278124Z" by `hhmmss.ssssZ`) | `123456.50` |
| `free/sqst` | `OPEN INPUT f REVERSED`, four fixed-length records | the last record first (X3.23 OPEN: REVERSED positions at the end, READ delivers the previous record) | 4.0-early-dev reads forward, REVERSED ignored |
| `2002/condcomp2` | `01 c CONSTANT FROM v` with a later `>>DEFINE v ... OVERRIDE` | the value in effect where the entry stands (2023 7.3.4 rule 5; 13.10) | the variable's last value |
| `2002/condcomp` (no oracle) | `>>DEFINE w AS LEVEL * 4 + 1` | a compilation variable stands where a literal may (7.3.11.4 rule 1) | refused: the parser wants a literal |
| `2002/condcomp` (no oracle) | `>>EVALUATE`; `>>IF NOT (...)` | 7.3.13; a complex condition (7.3.8.2 rule 1d) | `>>EVALUATE` ignored with a warning, every branch kept; `NOT (` refused |
| `free/moveall` | `MOVE ALL "123"` to a `PIC 99V99` item; `MOVE ALL "12"` to a `PIC 9(5)` item | **31.00**, the text's own example (XVII-82, X3J4 interpretation B-23): the literal repeated to the item's character positions, then moved as an unsigned integer; and **12121** likewise | 12.00 and 21212 |
| `2002/userfn`, `2002/userfnx` | a user-defined function's numeric parameter given an expression (`twice(a + 4)`) or a negative literal (`twice(-7)`) | BY CONTENT into a copy described like the parameter, as for COMPUTE (2023 8.4.3.2.4 rule 5b; 14.8.2.3.3 rule 2a): **50** and **-14** | 0 and 1400 |
| `free/callexc` | `CALL` of a program that is not there, ON EXCEPTION DISPLAY ... NOT ON EXCEPTION DISPLAY ... | the ON EXCEPTION phrase, then the end of the CALL (2023 14.9.4.4 general rule 3h1) | both phrases, when ON EXCEPTION falls through; tests/gen/gen-flow.py counts the extra line apart |
| `free/evalonce` | `EVALUATE FUNCTION INTEGER(FUNCTION RANDOM * 6) + 1` with `WHEN 1` ... `WHEN 6`, 600 times | the subject assigned its value once, at the beginning (2023 14.9.13.4 rule 3c; X3.23-1985 EVALUATE general rule 1c): a face every time | the expression evaluated again for each WHEN: 148 of 600 rolls match no face |
| `2002/userfnsub` | an EVALUATE subject holding a user function call -- an expression, a condition, a subscript -- with several WHENs | evaluated once, at the beginning (2023 14.9.13.4 general rule 3): its calls made **once** | made again for each WHEN tested |
| `2002/userfninsp` | INSPECT TALLYING and STRING with an operand that is a user function, the function itself doing an INSPECT or a STRING | the outer statement undisturbed: **6** dots tallied, `<abab>` strung | the inner statement takes the runtime's state: 0 tallied, the STRING stops after `<` (and a user function as a REPLACING or CONVERTING operand is refused: `2002/userfninsp2` has no oracle) |
| `2002/userfnnest` | the same, the expression holding a user function call itself: `twice(twice(a) + 1)`, as an argument, a subscript, a condition's operand | the inner call made first, its result in the expression: **86** | 0, so the subscripts, conditions and the UNTIL loop that use it go astray |
| `2002/userfnonce` | a function with a side effect, `bump(bump(0) + 0)`: an expression argument beginning with a call | each call made once, the argument the inner result: **7** | 4 (the expression passed as 0, as in userfn); every other call counted the same |
| `2002/fnvarying` | `PERFORM VARYING i(pick()) FROM base() ...`: the order of the two calls at the first set | the item's subscript, then FROM, the identifiers of the statement evaluated as written (2023 14.6.4; both are called at every set, 14.9.28.4 rules 7 and 12): **pick, base** | base, pick; the augmentations and the AFTER resets agree |
| `gen/vary` | `PERFORM VARYING a ... AFTER b ... AFTER c ...` whose first condition is true at once: the third item | every item is set, left to right, before a condition is tested (2023 14.9.28.4 rule 13 a; X3.23-1985 VI-115, and for three VI-120 "the mechanism is the same") | the third and later are set only when the loop outside them is entered, and keep what they held otherwise |
| `2002/refmodrest` | `FUNCTION LENGTH (s(i:n))` and BYTE-LENGTH of a part of computed length | the part's length, **5** (8.4.3.3.4 rule 6: the part is the item referenced; LENGTH counts its positions, 15.57) | 20, the whole item's; LENGTH OF, the string functions, INITIALIZE of a part and MOVE's general rule 1 agree |
| `2002/basedlocal` | a BASED entry in LOCAL-STORAGE of a RECURSIVE program, the program calling itself | its implicit pointer NULL at each activation (13.18.5.4 rule 2; the section is the activation's and the association ends with it, 13.6, 8.6.5): **b is NULL** at every depth | NULL at depth 0 only: the inner activations see the outer one's address |
| `free/lenrefmod` | `FUNCTION LENGTH (a(s:l))` with a computed start or length | the part's length, 4 for `a(3:4)` (the argument is the reference-modified item) | the whole item's, 10 |
| `free/rwfig` | a report field's VALUE a figurative constant: `PIC 9(3) VALUE ZERO`, `PIC ZZ9 VALUE ZEROS`, `PIC X(2) VALUE QUOTE` | the constant's value in the field: `000`, `  0`, `""`; ZERO edited through `$$9.99`, `+ZZ9`, `**9.9` (` $0.00`, `+  0`, `**0.0`, as IBM's IKFCBL00 prints them) (X3.23-1985 IV-12, a figurative constant wherever a format has a literal; the VALUE clause's rules) | blanks for ZERO and QUOTE; SPACE and ALL literals agree |
| `2002/intr2002` | `FUNCTION TEST-NUMVAL-C ("EUR 12.50", "EUR")` | **0**: a currency string, a space, digits conform (2002 15.55.2 rule 5; 15.76) | 2, though its own NUMVAL-C converts the same string to 12.50 |
| `fixed/utf8cols` (no oracle) | a fixed-form line whose UTF-8 characters put column 72 past byte 72 | columns count characters (the user's ruling, docs/dialect.md) | counts bytes: the literal runs into the sequence area |
| (not a test) | a numeric literal as a CALL argument (`CALL X USING 1234`, by reference or by content) | its digits, read through the callee's picture (the 85 text leaves the literal's class to the callee) | a 4-byte big-endian binary: a `PIC 9(4)` callee reads `0042` |
| (not a test) | `CALL 'twice'` when the program is `TWICE` | found: program-names are words, case is not significant (the static link folds them the same way) | not found (a case-sensitive symbol lookup) |
| `fixed/rwcode` (no oracle) | Report Writer `RD ... CODE "A1"` (one report, or two sharing a file) | each record begins with the code, the lines' columns after it (X3.23-1985 XIII 3.6.4; 2023 13.18.12.4) | 4.0-early-dev writes an empty print file for any report with a CODE clause |
| `free/rwnopage` | the first body group of a report without a PAGE clause, LINE PLUS 2 | LINE-COUNTER plus the integer (X3.23-1985 XIII first print line rule 4d, 2023 13.18.35.4 rule 5c; cobol ISSUES-161) | the next line, whatever the integers; LINE-COUNTER 0 throughout |
| `free/rwnextend` | LINE-COUNTER of a report without a PAGE clause | the lines the report has used, NEXT GROUP's included (2023 13.18.37.4 rule 2; cobol ISSUES-148) | 0 throughout |
| `2002/rptuse` | the FINAL footing's SUM of a counter that has RESET ON FINAL | added in when its own footing is processed, at each break: 6.00 + 10.00 (X3.23-1985 XIII 3.20.4 rule 10b, 2023 13.18.54.4 rule 7a; cobol ISSUES-158) | once, at its reset: 10.00 |
| `free/sortvary` | an SD with RECORD IS VARYING: the DEPENDING ON item after RETURN; the lengths GIVING writes | the length of the record returned (X3.23-1985 VII RECORD clause; 2023 13.18.43.4 rule 15); each record at its own (14.9.40.4 rule 15b; cobol ISSUES-159) | the item is not set; every record as long as the longest |
| `free/idxvary` | an indexed file of variable-length records: a WRITE whose DEPENDING ON passes the range; a REWRITE whose record keeps an alternate key another record has; the first READ NEXT of two equal alternate keys | **44**, nothing written (as `free/vrec`); **02** on the REWRITE, "the record just written created a duplicate key value" (2023 9.1.13 Table 18, 02 c); **02** on that READ (as `free/altkey`) (cobol ISSUES-147) | clamps the length and writes the record, 02 for its duplicate tag; 00 on the REWRITE; 00 on the READ, 02 on the next |
| `free/linage` | a LINAGE file written `AFTER ADVANCING`, or with no ADVANCING phrase | LINAGE-COUNTER is the line the device stands on, 1 at OPEN; AFTER n moves n lines and then presents the record, BEFORE n presents it and then moves; no phrase is AFTER 1 (2023 13.18.34.4 rule 7; 14.9.51.4 rules 25-26; CCVS-85 SQ201M and SQ208M-SQ210M say where each line falls), so the first AFTER 1 lands on the body's second line, and a record BEFORE after an AFTER overprints its line (cobol ISSUES-146) | AFTER n writes n-1 blank lines and the record, so the record lands a line higher, and no phrase is BEFORE 1: SQ209M's AFTER test fills 40 lines of a page its claims give 39 |
| `free/moveonce` | `MOVE g TO cnt h2`, `g` a group over an OCCURS DEPENDING ON table whose DEPENDING ON item is `cnt` (2) | `g` identified once, at its current length: `cnt` gets 1 (from "31"), `h2` "31" (X3.23-1985 MOVE general rule 2; 2023 14.9.25.4 rule 1) | the whole group, maximum length, to `cnt`, then the group again at `cnt`'s new value for `h2`: 3 and "31a" |
| (not a test; tests/pictures.txt) | PICTURE order rules over 7,368 generated pictures | Table 10 and 13.18.40.3 rules 12a, 27, 29 (docs/conformance/picture.md) | agrees on 7,313; accepts 22 the rules forbid (`++Z`, `.$$`, `+P`) and refuses 33 the chart allows (`9P+`, `$P9`, `$++`, and `$ZZ`/`$**`, reading the leading `$` as a trailing one) |
| `2002/movecorr` (no oracle) | `MOVE CORRESPONDING` where a same-named pair would be an invalid MOVE (noninteger to alphanumeric, alphabetic to numeric, integer to alphabetic) | the pair does not correspond and is skipped; the valid pairs move (2023 14.7.6 rule 2; X3.23-1985 6.4.3 rule 2 says the same) | 4.0-early-dev refuses the statement ("invalid MOVE statement"), one error per such pair |
| `free/compn` | a `PIC 9(n) COMP-X` item: `ADD 50` to a `9(2)` item holding 90; `DISPLAY` of a `9(5)` item | Micro Focus's rule (docs/usage.md; COMP-X is MF's usage, so its reference decides): what the bytes hold, **140**, and shown at the field's capacity, as COMP-5 is (`00070000`) | truncates to the picture, 40, and shows the picture's digits, `70000` |
| `free/comp12` | COMP-1 and COMP-2 (IEEE floats) | the values GnuCOBOL computes, with three differences, all by Micro Focus's rules (docs/usage.md): `DISPLAY` in MF's form, `.15000000E 01` for 1.5; a statement with a float operand or receiver computes wholly in double, so `COMPUTE dec = 2 / 3 * s1` gives **1.00**; and `MOVE 0.0001` gives the nearest double, `.100000000000000005E-03` | `1.5`; 0.99, `2 / 3` taken in decimal first; `9.999999999999999E-5`, a unit in the last place below the nearest |
| `free/inspsigned` | INSPECT looking for, or bounding its range by, a signed numeric item holding -2 | finds `2`: every identifier that is signed is taken as unsigned (2023 14.9.22.4 rule 4 d; X3.23-1985 the same; cobol ISSUES-156) | finds nothing, and replaces nothing; a signed item inspected agrees |
| `free/filepos`, `2002/fileprev` | READ NEXT after a random READ that gave 23; an indexed REWRITE in sequential access with another key; READ PREVIOUS of a relative file after a REWRITE or a DELETE of the record read; the first of two equal alternate keys | **46**, no valid position (2023 14.9.30.4 rules 18 and 21); **21** (9.1.13); the record before it (rule 21); **02** (as `free/altkey`) (cobol ISSUES-154) | 00 or 10, reading on; 00; 10; 00 |
| `free/filereclen` | REWRITE of an indexed record by an 01 shorter than the longest; RETURN INTO of a record RELEASEd by a shorter 01 | the shorter 01's characters and then spaces (2023 13.18.43.4 rules 13 and 16; cobol ISSUES-154) | the characters an earlier record left in the area |
| `2002/startfirst` | READ PREVIOUS of a relative file over empty slots: records 3, 5, 7, read backwards from 5, and from 3 | 3 (the first existing lower number), then AT END, 10 (2023 14.9.30 GR 21; then 46) | 5 again, then status 00 reading on; its START FIRST, START LAST and the whole indexed half agree |
| `free/arithexpr` | `COMPUTE r = 2 ** 3 ** 2`; `COMPUTE r = z ** -1` with `z` zero | **64**: consecutive operations of one level run left to right, exponentiation included (X3.23-1985 6.2.3 (2); 2023 8.8.1.2 rule 3; Micro Focus's reference says the same); and a **size error**: zero to a power not above zero (6.2.3 (5)a; rule 6a) | 512, right to left; and 0 |
| `free/compxmf` | `MOVE -1` to a `PIC XX COMP-X` item; `ADD 50` ON SIZE ERROR to a `PIC 9(2) COMP-X` item holding 90 | Micro Focus's rules for its own usage (docs/usage.md): **65535**, the negative value in two's complement "as if the item had been signed"; and the **size error**, the 9s deciding it, the item left at 90 (without the phrase the capacity takes 140) | 1, the magnitude; and 40, no size error, the item truncated to its picture |
| `free/comp5x` | the bytes of `PIC XX COMP-5` holding 258 | **02 01**: COMP-5 is stored in the machine's order, the X's only making it unsigned (Micro Focus's COMP-X and COMP-5 page) | 01 02, big-endian, as if it were COMP-X; every value agrees |
| `free/setcond` | `SET c TO TRUE`, `c` a condition-name on an edited item with an alphanumeric literal (`z,zz9.99` with `" 12.5"`; `xxbxx` with `"abcd"`) | the characters as written, `[ 12.5   ]` and `[abcd ]`, by the VALUE clause's rules (2023 14.9.39.4 rule 6; 13.18.63.3 rules 4 and 7-8), so the condition is true afterwards | edits them as a MOVE would, `[   12.50]` and `[ab cd]`, and the condition is then false |
| `free/setonce` | `SET I J K TO N (I)` and `UP BY N (I)` | N (I) once, as it was before the statement (X3.23-1985 SET rules 3d and 4; 2023 14.9.39.4 rules 2, 3) | read again for J and K, after I has changed |
| `free/setjust` | `SET c TO TRUE`, `c` a condition-name on a JUSTIFIED item | the literal as VALUE places it, `[ab   ]`, JUSTIFIED having no effect (2023 13.18.63.4, 14.9.39.4 rule 6), and the condition is true | moves it, `[   ab]`, and the condition is then false |
| `free/sortnofile` | the FILE STATUS and the USE procedure of a SORT's USING file that is not there | **35**, and the procedure runs: the file is opened as by an OPEN statement (2023 14.9.40.4 rule 12) | the status item is left as it was, and no procedure runs |
| `free/acceptnum` | ACCEPT of `-12.755` into `S9(3)V99` | **-012.75**: the number typed is converted, then truncated as MOVE would (the conversion is the implementor's, 2023 14.9.1.4) | -012.70: the text is cut to the item's five characters first |
| `free/copyquote` | `REPLACE =="abc"== BY =="rep"==` over `'abc'`; `=="it's"==` over `'it''s'` | replaced: the two quotation marks match each other as delimiters and the delimiter doubled is one of that character (2002 and 2023 7.2.4.4 rule 8c4, COPY's rule 9c4) | not replaced: a literal matches only in the quote it was written with |
| `2002/fnreturn` | the intrinsics' returned values, 169 calls | as the oracle, but for four: EXP(20), EXP10(10.5) to the 15 significant digits a double holds (native arithmetic: an implementor-defined approximation, 2023 15.34.4, 15.35.4); ANNUITY(0.1, 1) exactly 1.1; NUMVAL-F("1.5E3") 0, its exponent unsigned where 15.69.3 requires the sign | about 34 digits; 1.0999999999; 1500 (though its own TEST-NUMVAL-F finds the same error at position 5) |
| `free/rwsign` | a report group entry with SUM (or SOURCE) and no COLUMN | not presented: the counter sums, nothing prints (X3.23-1985 XIII 3.11.4 rule 1) | presented at column 1 |
| (not a test) | relative slots on disk | the same 4-byte RDW per slot, zero for an empty slot; slot = 4 + maximum record (docs/indexed.md) | an 8-byte native `size_t` length per slot, 0 for empty |
| `free/hotdec` (found by tests/gen/gen-native.py) | `ADD p TO p r`: the operand is also the first of two receivers (`p` 123.45, `r` 108.31) | the operand's value goes to a temporary first, and the temporary is added to each receiver in turn: `p` 246.90, `r` **231.76** (X3.23-1985 6.4.6, multiple results in arithmetic statements, VI-69) | reads `p` again for `r`, after `p` was stored: 355.21 |
| `free/divremse` (found by tests/gen) | `DIVIDE 7 INTO 1000 GIVING q REMAINDER r ON SIZE ERROR`, `q` a `9(2)` item: a size error on the quotient | both `q` and `r` unchanged (X3.23-1985 VI-81 DIVIDE general rule 8a: no remainder calculation is meaningful); rules 6 and 8b (remainder from the truncated quotient under ROUNDED; a size error in the remainder alone) agree | `q` unchanged, but `r` stored: 6, the remainder of the quotient it did not store |
| `free/divremu` (found by tests/gen/arith85.py) | `DIVIDE -7 BY 2 GIVING q REMAINDER r`, `q` an unsigned `9`, `r` an `S9` | under `-std=85`, the remainder is the dividend less the product of the quotient **as stored** (its magnitude in an unsigned item) and the divisor (X3.23-1985 VI-81, DIVIDE rule 6): -13, a size error, `r` unchanged; under `-std=2002` a signed subsidiary quotient (2002 and 2023 14.9.12, general rules 6c and 7): -1. The user's ruling, 2026-09-30: each edition as its text says; CCVS is silent | the signed quotient under both, -1: the later editions' rule; under `-std=cobol2002` it agrees (tests/2002/divremu) |
| `free/editins` (found by tests/gen) | a simple insertion character (`,` `B` `0` `/`) in an edited picture: `Z/ZZZZZZ.ZZ` holding 3387.1, `***/999999.9999`, `*999.9B99` | one embedded in a zero-suppression or floating string, or immediately right of it, is part of the string and takes the replacement character while suppression lasts; one outside such a string is itself (X3.23-1985 VI-34, VI-35, editing rules 7 and 8): `    3387.10`, `****027843.4190`, `1472.3 19` | keeps the insertion character in the suppressed part (`' /  3387.10'`, `***/027843.4190`), and prints a B anywhere in a check-protected picture as `*` (`1472.3*19`); agrees on a `0` inside a floating string, which this compiler had wrong |
| `free/negcmp` (found by tests/gen) | a relation condition against a negative numeric literal with more integer digits than the subject: `n00 >= -316940`, `n00` an `S9(4)V9(3)` item holding 9884.108 | the literal's algebraic value: true (X3.23-1985 VI-55: the comparison is by algebraic value, and the number of digits a literal represents is not significant); the same value in an item, or as `- 316940`, agrees | false, as if the literal were unsigned; with the value in an item, or a negative literal within the subject's digits, it agrees |
| `free/inspord` (found by tests/gen) | an INSPECT with several REPLACING phrases: `replacing all "b" by "1" all "1b" by "1b" all "1" by "a" after initial "1"` over `,Bb1baB` | the comparison cycle goes position by position; at each, the phrases are tried in the order written and the first match wins, the next cycle starting right of it (X3.23-1985 VI-96, general rule 6); a LEADING run starts where the phrase was first eligible (rule 13c): `,B11baB` | applies each phrase over the whole item before the next: `,B111aB`; the same in the FIRST and LEADING cases of the test. tests/gen checks every generated INSPECT against tests/gen/inspect85.py, these rules written out, rather than against the oracle |
| `free/strovf` (found by tests/gen) | a STRING whose POINTER is past the receiver and whose sources give nothing to move: `string s delimited by ","` into a 6-character item with the pointer at 9, `s` beginning with the comma | no overflow: the test is made "before each move of a character" (X3.23-1985 VI-133, STRING general rule 9; the same words in 2002 and 2023, and NIST's NC217A tests the pointer only with characters to move); `N`, the receiver and pointer unchanged. With a character to move it is the overflow, as everywhere | the overflow on entry, whatever the sources hold. MS COBOL 5.0 does the same, and this compiler did too until 2026-09-30. A POINTER below 1 breaks rule 5 (undefined): there all three give the overflow at once |
| `free/fnargrm` (found by majesty's csv2fw port) | FUNCTION LENGTH of a reference modification with a computed start and a literal length: `length(t(p:1))`, `t` an 8-character item | 1: the length "specifies the size of the data item to be used in the operation" (X3.23-1985 IV-23, reference modification general rule 4b) | 8, the whole item; with a literal start, `t(2:1)`, it agrees. The test's NUMVAL, REVERSE and NUMVAL-C lines, the defect this compiler had, agree |
| `2002/constent` (found by the X-COBOL survey, ISSUES 120) | a constant entry `CONSTANT AS BYTE-LENGTH OF rec-key(1)`, `rec-key` a `PIC X(8) OCCURS 5` element | **8**: the BYTE-LENGTH function's value for that element (2023 13.10.4 rule 5); its subscripts are literals (rule 3) because every occurrence has the one size, so the name without them is an element too | 40, the whole table, subscripted or not. GnuCOBOL 4.0-early-dev also dies with SIGSEGV on a constant-name defined twice with the same value, which rule 9 allows (tests/2002/constdup, no oracle) |
| `2002/concatfig` (no oracle; X-COBOL survey, ISSUES 120) | a concatenation with a figurative operand: `ZERO & "1" & ZERO` | **010**: rule 1 lets either operand be a figurative constant, of the other's class (2002 and 2023 8.8.3.2 rule 1; general rule 1a) | refused: "only literals with the same category can be concatenated". `2002/trimchars` has no oracle either: 4.0-early-dev has TRIM's 2014 form, not 2023's characters to delete |
| `free/progscope` (no oracle; ISSUES 120) | CALLs between contained programs, in and out of scope (2023 8.4.6.3) | a program out of scope is not found: ON EXCEPTION; in scope, it runs and the phrase is not taken | 4.0-early-dev takes ON EXCEPTION after some CALLs that succeeded, calls a containing program from inside it although it is not COMMON (`deep` calling `box`), and dies with SIGSEGV there |
| `2002/rmode` (ISSUES 120) | `COMPUTE r ROUNDED MODE PROHIBITED = 3.000`, `r` a `PIC S9` | stored, 3: the value is exactly representable, and PROHIBITED raises the size error only when it is not (2023 14.7.4.3 rule 7) | the size error, as if the literal's decimal places alone made it inexact; the other seven modes agree |
| `2002/comp5x8` (ISSUES 120) | `PIC X(8) COMP-5` holding 2^64 - 1, and 258 | Micro Focus's reading (docs/usage.md): eight bytes in the machine's order, unsigned, all they hold -- **18446744073709551615**, and 258's bytes 02 01 00 ... from the low end, BINARY-DOUBLE UNSIGNED's layout | 8446744073709551615, the twentieth digit lost (19 digits kept), and the bytes big-endian, as for `free/comp5x`; its -std=mf the same |
| `free/envvar` (ISSUES 120) | ACCEPT ... FROM ENVIRONMENT-VALUE with ON EXCEPTION and NOT ON EXCEPTION, the variable present; and with no name chosen, or no such variable | the variable present: NOT ON EXCEPTION runs. Absent: ON EXCEPTION, and the item -- "undefined" by Micro Focus's ACCEPT rule 8 -- is left as it was (**ruling**) | runs neither phrase when the variable is present; blanks the item on the exception |
| `free/mf-scrdims` (ISSUES 124) | ACCEPT ... FROM LINES and FROM COLUMNS with no terminal | the terminal's size, 24 by 80 when there is none (BP-E32) | starts curses, cannot with no terminal, and stops the program before any output |
| `2002/mf-compx8` (ISSUES 124) | PIC X(8) COMP-X given values past 2^63 by COMPUTE | the field's capacity, 2^64 - 1, big-endian (MF's COMP-X rules) | refuses a numeric literal past 2^63 - 1, and computes 2^63 + 5 as 2^63 - 5 and 2^64 - 1 as 1 |
| `2002/refmodneg`, `2002/refmodnegp` (found by tests/gen/gen-pos.py; the second has no oracle) | a length, a leftmost position or a subscript whose expression has an intermediate result below zero and an unsigned BINARY operand: `x(2:a - b + c)` with 8, 9 and 2 | the expression's value, 1 (leftmost-position and length are arithmetic expressions, 2023 8.4.3.3.3 syntax rule 4; 8.8.1): a part of one character | the difference computed unsigned: the part runs to the receiver's length, past the item; as a position or a subscript, an invalid address (SIGSEGV). With `b` signed, or in DISPLAY, it agrees |
| `free/movealnumbin` (**ruling**, 2026-12-24) | `MOVE` of a `PIC X(8)` item holding `00127384` to a `PIC S9(4) COMP` item | **7384**: the sender is taken as an unsigned integer (X3.23-1985 VI-105) and the receiver's digit positions filled "with zero fill or truncation on either end" (IV-16); 1974 says the same (II-76, I-86) | -3688, the value's low 16 bits, and 7384 when the sender is `PIC 9(8)` with the same digits. IBM's IKFCBL00 gives -3688 also (measured by cobc370) |

## Recheck against the current heads (2026-10-08)

Simon Sobisch, sent the table above, asked two things: what our "4.0"
is, and whether each row still holds against 3.3-dev and current
trunk, so that no one spends time on a divergence already fixed.  The
answer to the first is in "The GnuCOBOL that made the oracles": the
table was made against trunk r5627 (last changed 2025-12-08); the
oracle is now trunk r5725 (2026-10-05) and, beside it, the 3.x branch
at r5729 (2026-10-06), each image carrying its provenance.  For the
second, the whole harness ran against each head (`tests/run-tests.sh`,
then `ORACLE_TAG=3.3 tests/run-tests.sh`), each row's test with the
flags the row was established with; the harness compares GnuCOBOL's
output with the row's recorded one, so a row that still holds reports
"oracle agrees with its documented divergence", one that moved
reports a difference, and one whose divergence is gone produces the
standard's output.  The "(no oracle)" rows, which the harness does not
hand to GnuCOBOL, were compiled and run under each head by hand, and
the "(not a test)" rows were probed with small programs.

**Trunk r5725: every row reproduces.**  Nothing in the table above is
fixed on trunk; the column header now says which trunk.

**3.3-dev r5729** is a different compiler in places, and the branch has
fixes trunk lacks:

| test | 3.3-dev r5729 |
|---|---|
| `free/comp5x`, `2002/comp5x8` | **fixed**: `PIC XX COMP-5` holding 258 is `02 01`, and the eight-byte one holds all twenty digits, little-endian -- the standard's (Micro Focus's) reading.  Trunk still writes them big-endian and loses the twentieth digit. |
| `2002/refmodneg` | **fixed**: the expression's value, 1, as the text has it.  Trunk still computes the difference unsigned (and `2002/refmodnegp`, which was refused, now compiles on trunk and dies with SIGSEGV; on 3.3 it compiles and prints the text's answer). |
| `free/altkey` (and `free/idxbig`, not in the table) | **changed**: status **00** on every READ that delivers a duplicate alternate key where trunk gives 02 only after a READ NEXT; neither is the text's 02 throughout. |
| `free/notrunc` | **changed**: 4294967294 in all three forms (in place, GIVING, COMPUTE) where trunk gave it in place only; still not the magnitude. |
| `2002/userfn`, `2002/userfnnest`, `2002/userfnonce` | **changed**: an expression as a user function's argument is still passed wrongly, with other values (+18000 and +27400 for `twice(a + 4)` and `twice(-7)`; +22000 for the nested call; +03004 for the side-effect case) where trunk gave 0, 1400, 0, 4. |
| `free/compn`, `free/compxmf` | **changed in detail**: `COMP-X` still truncated to the picture and the negative MOVE still the magnitude, but `ADD 50` to 90 shows 00 (trunk 40), the displays drop the leading zeros, and the nine-digit `COMP-X` shows `4660` for 04660. |
| `free/rwsign` | **changed**: a SUM entry without COLUMN is presented twice, at column 1 and at its position, where trunk presents it at column 1. |
| `2002/fnvarying` | **refused**: `STEP` is a reserved word in 3.3 (the test's user function is named `step`); the row's behaviour could not be rechecked there. |
| `free/nestuse` (no oracle) | **fixed** on 3.3, the text's output exactly; trunk no longer hangs after the GLOBAL USE procedure but drops the line the procedure's caller should print after it. |
| `fixed/rwcode` (no oracle) | compiles on both heads now; the print file is still empty for a report with a CODE clause. |
| `free/progscope` (no oracle) | both heads: ON EXCEPTION taken after CALLs that succeeded, a containing program called from inside it although not COMMON, and a SIGSEGV at the end. |
| `2002/condcomp`, `fixed/utf8cols`, `2002/movecorr`, `2002/concatfig`, `free/numalnum` (no oracle) | still refused on both heads, the same messages. |
| the four "(not a test)" rows | probed, both heads: the mode-V length still excludes its header; a relative slot still carries an 8-byte native length; a numeric literal CALL argument is still a 4-byte binary (big-endian on trunk, `0042`; little-endian on 3.3, `2400`); `CALL "twice"` of a program named `TWICE` is still not found. |
| the pictures chart | not rechecked (7,368 generated pictures; `tests/pictures.txt` is the 4.0 run). |

Found by the same run, outside the table -- places where the 3.x
branch disagrees with us while trunk agrees (so with the 2002/2014
text as we read it), each worth a look upstream:

- `fixed/report`: `RD ... LAST DETAIL 11` refused, "unsigned integer
  value expected".
- `free/casermod`, `free/curdate`, `2002/anylen`, `2002/trim`: an
  integer intrinsic function (LENGTH, a date part) displayed at nine
  digits, `000000005` for 5.
- `free/datefn`: INTEGER-OF-DATE and its kin displayed at nine digits
  where trunk shows ten.
- `free/ebcdic`: a CODE-SET EBCDIC file reads back other bytes (142 021
  010 ... for 200 197 211 ...).
- `free/printer`: WRITE ADVANCING to a line sequential print file lays
  the lines out differently (the first three on one line, tabs between).
- `free/relative`: no status 23 for the REWRITE of an empty slot.
- `free/seqblock`, `free/seqbyte`: no status 04 for a short record.
- `2002/wide1`, `2002/wide2`: no 31-digit binary items ("binary field
  cannot be larger than 18 digits") -- a 2002 feature the branch lacks.

Two upstream build notes from the images' builder, not about the
language: r5729's `libcob/mlio.c` needs `-Wno-incompatible-pointer-types`
under GCC 14 or later with libxml2 2.12 or later (`const xmlError *`
callbacks), and `doc/cobcinfo.sh`'s awk regex is rejected by BusyBox awk.

gcobol's side is rechecked against GCC 17 under "Rechecked against
gcobol 17 (2026-10-08, kagura)" at the end of this document.

## A second witness: Microsoft COBOL 5.0 (2026-09-30)

Microsoft COBOL 5.0 (1993) is Micro Focus's compiler under Microsoft's
name. It is a COBOL 85 implementation of the period, run under the x86
project's DOS translator from the user's own diskettes
(`~/x86/disks/cobol50`). `tests/mfcheck.sh NAME...` converts a
tests/free program to fixed format with `$SET ANS85`, compiles, links
and runs it there, and prints its output beside ours. MS COBOL DISPLAYs
a numeric item without the point and with a trailing sign, so those
lines compare by digits and sign. Like GnuCOBOL it is a witness, not the
authority: the text decides.

On the ten programs of the 2026-09-30 disputes and fixes, it agrees with
this compiler throughout. That includes every case above where GnuCOBOL
differs:

| test | MS COBOL 5.0 |
|---|---|
| `free/divremu` | **as this compiler under `-std=85`**: the remainder from the quotient as stored, a size error on -7 / 2 into `9`, -13 into `S99`, -1.99 (the 85 text, VI-81 rule 6) |
| `free/divremse` | as this compiler: both receivers unchanged on the quotient's size error (rule 8a), rules 6 and 8b, the 22-digit product |
| `free/inspord` | byte for byte as this compiler: the comparison cycle, position by position (VI-96, rule 6) |
| `free/strovf` | **as GnuCOBOL**, against the text: the overflow on entry when the pointer is past the receiver, even with nothing to move. Its other three cases agree |
| `free/editins` | byte for byte as this compiler: insertion characters in the suppressed part, B outside a `*` string, a truncated zero's sign |
| `free/negcmp` | as this compiler: a negative literal's algebraic value |
| `free/abbrnot` | as this compiler: the text's five abbreviated examples equal their expansions |
| `free/odorecv` | as this compiler: OCCURS rule 3a and 3b |
| `free/mulwide`, `free/computewide`, `free/divround18` | as this compiler, digit for digit |

## A 74-era witness: MS-COBOL 4.65 (2026-09-30)

Microsoft MS-COBOL 4.65 (1982) is a subset of X3.23-1974 for CP/M-80, run
under the Z80 project's CP/M machine (`~/z80/z80-monster`, the compiler
in `~/z80/disks/mscobol`). `tests/cpmcheck.sh NAME|PATH...` converts a
free-format program to fixed format (uppercase outside literals, a
paragraph name before the first statement), compiles it, links it with
L80, runs it, and prints the listing's diagnostics and the screen beside
our output.

It is a witness for 74 practice, never for an 85 rule, and a narrow one:

- No 85 syntax: no scope terminators, no inline PERFORM, statements need
  a paragraph. Most tests/free programs are 85 programs and are refused.
- No `REMAINDER` and no `ON SIZE ERROR`: the listing marks both
  "UNRECOGNIZABLE ELEMENT IS IGNORED" and the program runs without them,
  so it says nothing about `free/divremu`.
- `INSPECT ... REPLACING` with more than one phrase stops the compiler
  ("Stack Underflow", a compiler error in phase 2), so it says nothing
  about `free/inspord`. Single phrases (`ALL`, `LEADING`, `FIRST`,
  `BEFORE`/`AFTER INITIAL`, `TALLYING ... CHARACTERS`) agree with this
  compiler.

On the `free/editins` pictures, it differs from the 85 reading in two ways:

| case | MS-COBOL 4.65 | reading |
|---|---|---|
| an insertion character inside a zero-suppression string (`Z/ZZZZZZ.ZZ`, `***/999999.9999`, `*0*9999999.999`, `**B909B9999.9999`) | kept while suppression lasts: `' /  3387.10'`, `***/027843.4190` | the 74 text (II-24, rule 8) and the 85 text (VI-35) say the same words: such characters "are part of the string". This compiler, MS COBOL 5.0 and edit85.py read that as replaced with the string; MS-COBOL 4.65 reads it as GnuCOBOL does. Not a 74-to-85 change: editing is absent from the 85 text's list of changes that may affect existing programs (XVII-54 to 56) |
| `$0$$.99` holding .42 | `' 0 $.42'` | contrary to both texts: the positions before the floating symbol are spaces (74 II-23, 85 VI-34, rule 7) |
| a value truncated to zero into a signed edited item: -32745520.019 into `$9+`, -500 into `99CR` | the sending value's sign: `$0-`, `00CR` | 74 says only "data item positive or zero" (II-22); 85 adds to rule 7 that the value used for editing is the value after truncation (VI-34), which is zero, so `$0+` and `00  `. A 74 program that relied on the old sign meets 85 here |

Simple insertion outside a suppression string (`/999`, `0999`,
`B999,999`) and `*999.9B99` agree with this compiler, as does
`witness/negcmp`. `tests/witness` keeps its recorded output.

## A pre-74 witness: IBM ANS COBOL on MVT (2026-09-30)

IBM's ANS COBOL compiler (IKFCBL00, the 1968 language with IBM's
extensions) runs on MVS 3.8j on the user's TK5 system, operated by
`~/mvsops` (`tk5-up`, `tk5-down`). `tests/mvscheck.sh PROG.cbl...` sends
each program as one job (COBUCL into a temporary library, then a RUN
step, as `~/cobc370/bench/run.sh` does) and prints its output beside
ours. It never boots or stops the system. `tests/witness/` holds
fixed-format programs both old compilers accept, with each one's
recorded output.

It is older than the 74 text: there is no INSPECT, and `/` is not a
PICTURE character. Where it runs:

| program | ANS COBOL (MVT) | reading |
|---|---|---|
| `witness/editinb` (the `free/editins` cases, `B` for `/`) | as this compiler on 12 of 13: insertion characters in the suppressed part, B outside a `*` string, the truncated zero's sign (`$0+`, `00  `) | |
| the same, `$0$$.99` holding .42 | `$0 $.42` | contrary to the text (VI-34, rule 7; 74 II-23), as MS-COBOL 4.65's `' 0 $.42'` is |
| `witness/divremu`: DIVIDE REMAINDER into an unsigned quotient | no size error; the remainder from the signed quotient: -7 / 2 gives Q=3 R=-1, -95 / 7 gives Q=13 R=-04, -7.39 / 3 gives Q=2.4 R=-0.19 | the 74 text (II-61, rule 5) and the 85 text (VI-81, rule 6) take the quotient item as stored; this compiler and MS COBOL 5.0 follow them under `-std=85`. IBM's practice is the reading that 2002 adopted and GnuCOBOL follows. A program from an IBM shop that depends on it gets that reading here under `-std=2002` |
| `witness/negcmp` | as this compiler: a negative literal's algebraic value | |

So on the remainder question the texts of 74 and 85, MS COBOL 5.0 and this
compiler stand on one side, IBM's MVT compiler, GnuCOBOL and the 2002 text
on the other.

## What we will not do

- Use cobc370 as an oracle for 85 semantics.
- Use IBM ANS COBOL (IKFCBL00) as an oracle for 85 or for ASCII.
- Treat GnuCOBOL default dialect as 85. cobc370 already had to
  pass `-std=mvs` so `V` did not grow a decimal point. Here:
  `-std=cobol85` (or the current GnuCOBOL name for that) on every
  oracle compile, documented in the test harness when it exists.
- Check in majesty's private datasets. Tests that need them run
  against `~/majesty` in place, the way clip's majesty A/B does.

## Differential testing

cobc370's `DIFFERENTIAL-TESTING.md`: unit tests missed a COMP
alignment error that selected zero of 24,525 transactions at
RC=0000. The majesty monthly batch — several dozen COBOL steps,
figures that already match C++ and dBase — is the same kind of
net. v1's last gate is that batch, not a green unit-test file.

Until the compiler can run that batch, smaller programs with
checked-in expected output carry the language. The report
byte-compare against `reports_cobol/` is the first differential
that matters.

## Report Writer, Stage 62 (2026-08-30)

Four divergences from GnuCOBOL 4, each pinned by a fixture's
`.oracle-expected`; the 85 text as cobc370 derived it (IKFCBL00
concurring) wins:

- REPORT FOOTING: GnuCOBOL takes a fresh page; Table 5 places it in
  the current page's footing area when it fits (free/rptctl).
- LINE n NEXT PAGE on a detail: GnuCOBOL ignores it when a body group
  is already on the page; rule 3c starts one (free/rptnext).
- SUM ... UPON: GnuCOBOL feeds the counter from every GENERATE; the
  text only from the named details (2002/rptuse).
- A sum counter after TERMINATE: GnuCOBOL leaves the final value;
  2.20.4(8) resets it with its footing's processing (free/rptctl).

## Intrinsic functions, Stage 63 (2026-08-30)

- The ALL subscript (X3.23a-1989: `FUNCTION SUM(TBL(ALL))`) is refused
  by GnuCOBOL 4 outright (`unexpected ALL`); ours expands the table's
  elements at compile time (free/fnall). NIST never exercises it.
- Result precision is implementor-defined; ours is a signed 18-digit
  decimal, scale 9 for the fractional class. GnuCOBOL computes in long
  double. Every NIST window and every value in free/intrinsics agrees
  after the receiver's truncation.

## Intrinsic functions, COBOL 2002 (2026-09-28, ISSUES-52)

Under `-std=2002`: ABS, EXP, EXP10, PI, SIGN, FRACTION-PART,
HIGHEST- and LOWEST-ALGEBRAIC (compile-time, from the argument's
picture or native range), BYTE-LENGTH (compile-time), YEAR-TO-YYYY,
DATE-TO-YYYYMMDD, DAY-TO-YYYYDDD, TEST-DATE-YYYYMMDD,
TEST-DAY-YYYYDDD, NUMVAL-F and TEST-NUMVAL, -C and -F. The three NUMVAL
formats are one scanner in libcob, so TEST-NUMVAL's error positions and
the conversions cannot disagree. 2002/intr2002 agrees with GnuCOBOL
everywhere but TEST-NUMVAL-C with a currency string (the table above).
The rest of 2002's list waits on its module -- NATIONAL, BOOLEAN,
exception handling, locales, ISO/IEC 14651 ordering -- and 2014's and
2023's additions (TRIM, CONCAT, the FORMATTED- family ...) are refused
naming their edition.

Found with it: NUMVAL-C's argument-2, a currency string, was parsed and
ignored (the 1989 text has it too); it is honoured now, through the
same scanner.

## GnuCOBOL 4 and the 2002 Report Writer clauses (2026-10-07)

GnuCOBOL 4.0 has no VARYING clause in a report group ("'ix' is not
defined"), refuses OCCURS on a LINE entry ("LINE with OCCURS is not
supported"), and for a report with PRESENT WHEN on a line or a CONTROL
FOOTING, or a multiple COLUMN clause, generates C that its own compile
step rejects (`rf_2 undeclared`, `f_27 undeclared`). Test 2002/rw2002 is
reviewed by hand against the text (standard-queue item 37).

## A second oracle: gcobol (GCC 15's COBOL front end; 2026-10-07)

Ruled 2026-10-07: gcobol -- GCC's COBOL front end, "another gcc,
welcome" -- joins GnuCOBOL as an oracle. The image is `gcobol:15`, built
from Fedora 42's `gcc-gcobol` package by ~/gnucobol/gcobol/15/daily.sh
(one image compiles and runs: the programs need libgcobol). The harness
compiles and runs every gate-2 program under it after GnuCOBOL's check
(`gcobol_check` in tests/run-tests.sh; `-ffree-form` / `-ffixed-form`
by the test's form, its default dialect): agreement is a note on the
PASS, a disagreement or a refusal is counted and listed in
`out/gcobol-differs.txt` but does not fail the test -- gcobol is young,
and the survey below is what the first run found. `GCOBOL=strict` makes
them failures; `GCOBOL=0` leaves the oracle out; a test whose comments
say "no gcobol" is skipped by it alone, and a `.gcobol-expected` beside
a test holds a documented gcobol divergence (none yet).

The first run (gcobol 15.2.1, 261 programs the oracles see): **125
agree, 66 differ, 70 refused**. The refusals are gcobol's gaps or ours
to keep: every Report Writer program (`cobol1: failed compiling`), every
user-defined function (internal compiler errors), the Micro Focus
dialect tests (expected), COMP-X / COMP-N / COMP-5 with X pictures,
floating-point literals (`1.5E3 is not a numeric literal`), LENGTH OF
("not ISO syntax"), FUNCTION TRIM of a literal, the `&` concatenation
operator, EXTERNAL AS, >>LEAP-SECOND, zero-length literals, a
reference-modified ACCEPT, nested-table SORT. The 66 disagreements are
each a question of which side the text is on; the three looked at first
all went against gcobol, GnuCOBOL and this compiler agreeing: `COMPUTE m
ROUNDED = 7 / 2` gives 3 there (fixed/compute), `-0,5` under
DECIMAL-POINT IS COMMA reads as -0,05 (free/dpcomma), ADD CORRESPONDING
leaves a field 9 that should be 0 (free/corr). The survey of the 66 follows; strict mode stays off until the
`.gcobol-expected` files for the implementor-defined class are written.
Where gcobol is wrong, the finding goes upstream (the user's standing
wish for cobc370 bugs applies here too).

### The 66 disagreements, classified (2026-10-07)

Classes: **G** gcobol wrong or lacking where the text, GnuCOBOL and this
compiler agree (candidates for a GCC bug report); **I** implementor-
defined, both answers allowed (a `.gcobol-expected` can record gcobol's);
**E** the environment (the clock, the command line, a device: marked "no
gcobol" in the test); **T** the text sides with this compiler against
BOTH oracles (checked against the text, kept). None so far is ours. A
G row rests on the test having been written against the text and
agreeing with GnuCOBOL; compute, dpcomma, corr, rmode, hotfn, dtformat
and negzero were re-read against the text today, the rest were not.

| class | tests | what gcobol does |
|---|---|---|
| G | compute, heldvalues | ROUNDED ignored: `COMPUTE m ROUNDED = 7 / 2` gives 3; DIVIDE ... REMAINDER likewise |
| G | edit, picedit | the editing symbols CR and DB inserted in the picture's case (`567cr`); the text inserts CR and DB |
| G | dpcomma | under DECIMAL-POINT IS COMMA the literal `-0,5` reads as -0,05 |
| G | corr | ADD CORRESPONDING leaves a field unchanged that should go to 0 |
| G | divremgiving, divremse, divremu, remrnd | REMAINDER zeroed on a size error, and computed from the rounded quotient (the text: from the truncated one); a negative remainder's sign lost |
| G | altkey, idxbig | I-O status 02 (a duplicate alternate key) not set; 00 instead |
| G | seqblock, seqbyte | I-O status 04 (a record shorter or longer than the FD) not set; the short record read as 00 |
| G | relative | status 23 where 24 (boundary violation, relative) is the text's; a relative WRITE's key handling |
| G | codesetrecs, ebcdic | CODE-SET ignored: the bytes written are the native ones |
| G | copyquote | REPLACE ... BY ignored (or quote matching in pseudo-text) |
| G | moveall, moverules | MOVE ALL "7" TO a 9(3) item gives 007 (the 1985 repetition rule, BP-O9, gives 777) |
| G | moveonce | a reference-modified receiver with a subscripted length evaluated twice |
| G | casermod | a function result reference-modified keeps the result's full width |
| G | cmpbytes | comparisons of unequal-length alphanumeric items with high-values padding wrong |
| G | stringrules | STRING ... ON OVERFLOW: the receiver changed and the pointer advanced although the overflow is detected |
| G | unstring | UNSTRING ... DELIMITER IN leaves the delimiter items blank |
| G | searchrules | SEARCH ALL finds the last of equal keys where the text leaves it unspecified -- our `bar` vs its `end`: **I** on a second look |
| G | setcond | SET condition-name TO TRUE with a numeric-edited VALUE moves the wrong value; `[ 12.5   ]` becomes `[    0.00]` |
| G | cancelrules | CANCEL leaves the program's files open: the reopen gives 41 (14.9.5.4 rule 4 closes them) |
| G | addressofarg | CALL ... BY REFERENCE ADDRESS OF item: the callee sees nothing |
| G | basedlocal | a BASED item is not NULL before ALLOCATE |
| G | allocinit | ALLOCATE ... INITIALIZED sizes the area by the first item only |
| G | init2002 | INITIALIZE WITH FILLER / REPLACING / DEFAULT: FILLER items left, REPLACING categories mixed |
| G | recnot | a RECURSIVE program's second entry runs the first's statements again |
| G | rmode | ROUNDED MODE TOWARD-GREATER of 0.001 gives 0 (1 is the text's) |
| G | hotfn | FUNCTION MOD(8, -4) gives -4 (0) |
| G | startfirst | START FIRST / LAST and READ PREVIOUS stop early |
| G | userfnonce, userfnrecv, userfnsub | user-defined functions: compiled, but silent or wrong (most others ICE) |
| G | wide1, wide2 | arithmetic past 18 digits silently zero or truncated (31-digit items are the text's) |
| G | numvaldigit | NUMVAL of a 19-digit string wrong |
| G | lineseq | a READ of a line sequential record into a numeric field leaves it blank |
| G | tabcols | a tab in a line sequential record not expanded to its column |
| G | picmix | an alphanumeric-edited picture's insertion with a numeric MOVE |
| G | floatext | FLOAT-EXTENDED's value lost |
| G | fnargbad | SQRT(-1) returns -1 where the function's value is undefined and EC-ARGUMENT-FUNCTION raised: **I** strictly, the value being implementor's |
| T | dtformat | FORMATTED-TIME in a basic format writes the decimal separator (`123456.50`): 15.3.3.2 says it does not appear in basic data -- GnuCOBOL does the same (its .oracle-expected); the TEST-FORMATTED-DATETIME positions differ too |
| T | negzero | a zero with a negative sign: inconsistent there (display `0000`, sign-separate `-0000`); here the stored sign is kept and DISPLAY shows `+` (cobol ISSUES-122, GnuCOBOL agrees byte for byte) |
| I | arith, hotarith, hotarith2, hotdec, hotmuldiv, hotwrap, notrunc | a result past the receiver with no SIZE ERROR phrase: gcobol keeps what the binary item can hold, this compiler and GnuCOBOL truncate to the picture (the text leaves it undefined) |
| I | comp12, datefn, divremu's display, returncode | DISPLAY of a floating-point item (`1.5` vs `.15000000E 01`), of an integer function (`+1` vs `0000000001`); RETURN-CODE's size (9(4) vs 9(9)) |
| I | packedpad | an invalid nibble in a COMP-3 item: both answers are the implementor's |
| I | copybook | a COPY REPLACING that lands in a picture: the edited picture's form |
| E | fixclock, acceptyyyy | COB_CURRENT_DATE is GnuCOBOL's; gcobol reads the real clock -- marked "no gcobol" |
| E | args | ARGUMENT-NUMBER counts the program name there (an extension's semantics) -- "no gcobol" |
| E | printer | the print device's spacing -- "no gcobol" |

The refusals (70) are listed above by kind; none is a program this
compiler should refuse.

### Rechecked against gcobol 17 (2026-10-08, kagura)

Simon's advice: GCC 17 is the line COBOL fixes land in, nothing before
it gets backports, so a disagreement is worth his time only if it
stands on 17.  Run on kagura (x86-64) by its session, the harness at
3632e2d7 with `GCOBOL_IMAGE=gcobol:17` -- the image "gcobol 17.0.0,
COBOLworx build 4556, gcc snapshot 2026-10-06, gcc commit 7afc59",
digest 5cc84f48 -- beside gnucobol:4.0 at trunk r5725 (digests 38fe34d1
builder, b3c1efc1 runtime).  **122 agree, 57 differ, 71 refused, 4
skipped** of 254 (GCC 15 on the Mac: 126, 63, 70, 4 of 263).  Against
the table above, by test:

- **Fixed on 17, "gcobol agrees" now -- nine rows, off Simon's list:**
  casermod, ebcdic, lineseq, numvaldigit, remrnd, rmode, tabcols,
  unstring (G), hotdec (I).  The G ones stood only on 15 and are noise
  by his rule.
- **Still differ on 17 -- 47 rows, their class carried over** (the diffs
  were not re-read against the text this time): G addressofarg
  allocinit altkey cancelrules cmpbytes codesetrecs compute copyquote
  divremgiving divremse divremu dpcomma edit floatext fnargbad
  heldvalues hotfn idxbig init2002 moveall moveonce moverules picedit
  picmix recnot searchrules seqblock seqbyte setcond startfirst
  stringrules userfnrecv wide1 wide2; T dtformat negzero; I arith comp12
  copybook datefn divremu hotarith hotarith2 hotmuldiv hotwrap packedpad
  returncode.  (divremu is in the table twice, a G row for the remainder
  zeroed on a size error -- `r=+5` becomes `r=+0` on 17 still -- and an I
  row for its display; both stand.)  Nine fixed, 34 G, 2 T and 11 I
  still differing, three not reached, four skipped, three newly refused:
  66.
- **Refused on 17 where 15 compiled -- three, regressions to report:**
  `free/corr` ("cobol1: internal compiler error: Segmentation fault"),
  `free/relative` ("syntax error, unexpected RELATIVE" on the SELECT),
  `2002/basedlocal` (the link fails, `collect2: ld returned 1`).
- **Not reached -- three:** notrunc, userfnonce, userfnsub failed the
  GnuCOBOL gate on that host first (below) and were not handed to gcobol.
- **Skipped as designed -- four E rows:** acceptyyyy, args, fixclock,
  printer ("no gcobol").
- **New disagreements, not in the table -- ten, a first look, class
  provisional:** `2002/acceptrm` (a reference-modified ACCEPT, refused by
  15, now `a00defghwxyz` for `a13defghwxyz`; G), `2002/bindouble`
  (BINARY-DOUBLE's extremes and the size error at the maximum; four
  lines for our five; G), `free/checked64` (none of the 26 lines
  printed; G), `free/classbytes` (the NUMERIC class test over all 256
  bytes: `numeric 0225 not 0031 from 0001 to 0254` for `numeric 0010
  not 0246 from 0048 to 0057`; G), `free/divround18`
  (`131629575978.525847` for `.526025`: intermediate precision, likely
  I), `free/moditem` (FUNCTION MOD by an item gives -7 for 0, hotfn's
  family; G), `fixed/move` (`2286` for `5678` on a test GCC 15 agreed
  with: a probable 17 regression; G), `2002/sortnested` (a nested-table
  SORT, refused by 15, now ordered wrongly; G), `free/strovf` (the
  overflow flag `O` for `N`, stringrules' family; G), `2002/userfnnest`
  (user-defined functions compile on 17 and give wrong values; G).

Two things the run says about GnuCOBOL rather than gcobol.  Trunk
r5725 on x86-64 fails nine of the harness's GnuCOBOL checks that the
same revision passes on aarch64 (the Mac, 1270/0 the same day):
`fixed/copytext` refused (line 16), and `free/notrunc`, `2002/fnvarying`
and six user-function tests (`userfn`, `userfncount`, `userfndisp`,
`userfnonce`, `userfnsub`, `userfnx`) disagreeing with their recorded
output.  They group: the six user-function argument rows and the
PERFORM VARYING call-order row are answers that come from an
argument's evaluation order or a value read where none was written,
which the host's C compiler decides; `notrunc` is the unsigned COMP-5
wrap; `copytext` is one COPY text case refused on x86-64 alone.  And cobc itself (not compiled programs)
dies on a closed pipe (`cobc --version | head -1`): SIGPIPE caught and
a segfault on 3.1.2 and trunk, an abort on 3.2, not reproduced on 3.3
r5729; timing-dependent, recorded by the public-mirror session.

Method notes from kagura for the next run: the harness rebuilds
neither `out/s32-cobc` nor the host emulators, and five-day-old ones
hung `seqblock` and failed `scrinsert` before the tools were rebuilt;
`out/gcobol-differs.txt` is keyed by basename, so `2002/divremu` and
`free/divremu` share a row (57 rows for 56 names); about 31 minutes
there, container start 1.2 s.
