# Behavior points

A behavior point is a construct whose treatment depends on which
standard year, or which dialect, a program was written for. Each one has
a stable id. The id appears here, in the compiler's message, and in the
tests, so the three stay in step.

The rule for the compiler: every site that meets a point calls
`bp(point, line)` (`src/cobc/diag.h`), and the policy (silent, warn, and
later refuse) lives in that one function and its table, keyed by `-std`
and the warning flags. A site never decides for itself. That is what
lets a new switch be one table change instead of a hunt through the
compiler.

Plan and reasoning: [standards.md](standards.md).

## Switches

| switch | today |
|---|---|
| `-std=85` (also `-std=cobol85`) | the default: X3.23-1985 and the X3.23a-1989 intrinsic functions |
| `-std=74` | refused: 74 programs compile as 85, and `-warn-74` flags where their meaning changed; full COBOL 74 is cobc370's job |
| `-std=2002` | COBOL 2002, Stage B of standards.md (any other `-std` is refused) |
| `-std=2014` | COBOL 2014 (2026-10-07): 2002 and the 2014 additions as they land |
| `-std=2023` | COBOL 2023 (2026-10-07): 2014 and the 2023 additions as they land; the class R points below are refused |
| `-dialect=mf` | Micro Focus's own forms, the class D points below, are taken; without it each is refused naming the switch. The one dialect: by the user's ruling (2026-10-01) Micro Focus is the dialect a switch is for, its reference being written down as the standard is |
| `-dialect=gnucobol` | GnuCOBOL's own forms, the class G points below, are taken; without it each is refused naming the switch. By the user's ruling (2026-10-04) a GnuCOBOL form is accepted only under this switch and is **never the default**: much of what is GnuCOBOL's alone is its C runtime showing through the language |
| `-warn-74` | warns at every class M, O and N point below; never changes the output |
| `-warn-extensions` | warns at every class E and D point that calls `bp()` (an extension to the standard the program is compiled for); never changes the output |

Without `-warn-74` the compiler is silent at every point, and its
assembler is byte-identical to what it was before the registry existed
(checked across the whole suite, 113 programs, when this landed).

## Class M — COBOL 85 changed the meaning

The 85 meaning is applied. A 74 program compiles cleanly here and
computes something different, which is why these are the points that
matter most.

| id | construct | COBOL 85 (applied) | COBOL 74 | detected when |
|---|---|---|---|---|
| BP-M1 | `PERFORM VARYING ... AFTER` | the outer item is augmented, then the inner one is reset from its FROM | the inner item is reset first, from the outer item's old value | an AFTER item's FROM is an outer VARYING item of the same statement |
| BP-M2 | a receiving group holding an `OCCURS DEPENDING ON` table whose DEPENDING ON item is inside it | the group's maximum length (X3.23-1985 XVII-54, change 8) | its current length | the whole group (no subscript, no reference modification) receives a MOVE, or anything lowered as one (`READ ... INTO`) |

BP-M1 is detected by the same symbol only. An outer item reached
through `REDEFINES` or `RENAMES` would change the bounds just the same
and is not flagged yet.

## Class O — obsolete in COBOL 85, deleted by the next revision

Accepted under `-std=85`, as the 1985 text requires: a conforming
implementation must support its obsolete elements. They are what a
74-era program most often carries, so `-warn-74` names them to
encourage the update.

Checked 2026-09-28 against the texts. Each row is an item of the 1985
text's Obsolete Language Element List (FIPS PUB 21-2, XVII-81 ff; the
item number is in the construct column). That list says obsolete
elements "will be deleted from the next revision", and ISO/IEC
1989:2002 did so: its Annex F.1 item 1 (page 810) names all eighteen
items as removed. One part survived a revision longer. 2002 removed
the Debug module but kept debugging lines and the `DEBUGGING MODE`
phrase as obsolete (its G.2 item 2), and ISO/IEC 1989:2014 removed
those (Annex E.2 item 19, page 891), so BP-O12 says 2014. None of the
eighteen appears in ISO/IEC 1989:2023.

| id | construct | effect here |
|---|---|---|
| BP-O1 | `ALTER` (item 10), and the bare `GO TO` it rewrites (item 14) | implemented |
| BP-O2 | comment-entries: `AUTHOR.`, `INSTALLATION.`, `DATE-WRITTEN.`, `DATE-COMPILED.`, `SECURITY.` (item 3), and `REMARKS.` (a 74-era paragraph taken with them) | comments |
| BP-O3 | `STOP literal` (item 16) | the literal is displayed and the run goes on |
| BP-O4 | `OPEN ... REVERSED` (item 15) | implemented |
| BP-O5 | `MEMORY SIZE` (item 4) | no effect |
| BP-O6 | `LABEL RECORDS` (item 7) | no effect; under -std=2002 refused, but kept under `-dialect=mf` (MF: documentary only), 2002/mf-labelrec, bad/std2002-labelrec (ISSUES-124) |
| BP-O7 | `VALUE OF` (item 8) | no effect |
| BP-O8 | `DATA RECORDS` (item 9) | no effect; under -std=2002 refused, but kept under `-dialect=mf` (MF: documentary only) (ISSUES-124) |
| BP-O9 | `MOVE ALL` a literal of more than one character to a numeric or numeric-edited item (item 2) | implemented: the literal repeated to the item's character positions, then moved as an unsigned integer (IV-11; the text's example on XVII-82, `ALL "123"` to `99V99` giving 31.00) |
| BP-O10 | `RERUN` (item 5) | no effect |
| BP-O11 | `MULTIPLE FILE TAPE` (item 6) | no effect |
| BP-O12 | debugging lines, `D` in column 7, and `WITH DEBUGGING MODE` (the Debug module, item 18) | comments without the clause; compiled with it (VI-10, rules 4-5) |

Already refused rather than accepted, so not points: section segment
numbers (Segmentation, item 17), `ENTER` (item 13) with the
Communication module (items 11 and 12), and `USE FOR DEBUGGING` (the
rest of the Debug module, item 18), refused with a message naming it.
Item 1, double character substitution, does not arise on an ASCII
machine. That accounts for all eighteen items of the list.

Under `-std=2002` each of these is refused, naming the deletion
(F.1), with one exception: comment-entries, which are taken there as
comments and warned under `-warn-extensions` as BP-E24 (the user's
ruling, 2026-10-01).

## Class N — a word COBOL 85 reserved, used as a name

A reserved word is never a user-defined word (X3.23-1985), and the
compiler refuses one wherever a program names a data item, index, file,
paragraph or section, or a SPECIAL-NAMES class, alphabet, symbolic
character or mnemonic (cobol ISSUES-43; the list is GnuCOBOL's
`-std=cobol85`, 348 words). The exception is a word the 1985 text newly
reserved that 74-era programs really use as a name. They are accepted,
and `-warn-74` names them so the program can be updated.

| id | construct | accepted words | why |
|---|---|---|---|
| BP-N1 | a newly reserved word naming a data item (or other user-defined word) | `CLASS`, `OTHER`, `TRUE`, `FALSE`, `ANY` | the Open Systems suite's payroll programs name items `CLASS` (PAACEMP, PACHKTBL, PAMANCHK, PAPRECHK) and `OTHER` (PAACEMP); `TRUE`, `FALSE`, `ANY` were taken with `OTHER` in 91e6807f |

The set is data-driven, not the full list of words 85 added: every
corpus was surveyed (majesty, the Open Systems suite, CCVS-85, the
tests) and these are the only reserved words any of them uses as a
name. A word joins the set when a real program needs it, as a dialect
does.

## Class E — extensions to the standard a program is compiled for

Implementor and dialect features this compiler accepts. Each calls
`bp()` and warns under `-warn-extensions` (2026-09-29), for the edition
where it is an extension: a point marked 85 is standard COBOL 2002 and
warns only under -std=85. Never changes the output.

| id | construct | source | an extension under | in ISO/IEC 1989:2023 |
|---|---|---|---|---|
| BP-E1 | `RETURN-CODE` | IBM, Micro Focus, GnuCOBOL | 85, 2002 | no: a special register of those dialects; the standard returns a value through `PROCEDURE DIVISION RETURNING` |
| BP-E2 | `GOBACK` | IBM / majesty (docs/dialect.md) | 85 | yes, from 2002 (14.8.17; 2023 14.9.18) |
| BP-E3 | `COMP-3`, `COMP-5`, `COMP-1` (RM/COBOL's binary integer with a PICTURE), `COMP-4` (BINARY), `COMP-X` (MF's unsigned big-endian binary, PIC 9(n) or X(n)), `COMP-6` (unsigned packed decimal, no sign nibble; signed, COMP-3) | IBM, GnuCOBOL / majesty, RM/COBOL, Micro Focus | 85, 2002 | no; the standard's are `PACKED-DECIMAL` and `BINARY` (and the floating types, not `COMP-1`) |
| BP-E4 | `SIGNED-INT`, `UNSIGNED-INT`, `SIGNED-SHORT`, `UNSIGNED-SHORT` | GnuCOBOL / majesty | 85, 2002 | no; `BINARY-LONG`, `BINARY-SHORT` [SIGNED / UNSIGNED] |
| BP-E5 | `BINARY-CHAR`, `BINARY-SHORT`, `BINARY-LONG`, `POINTER` | GnuCOBOL / majesty | 85 | yes, from 2002 |
| BP-E6 | `STOP RUN identifier` / `RETURNING n` | RM/COBOL, GnuCOBOL | 85, 2002 | no: the standard form is `STOP RUN WITH {ERROR / NORMAL} STATUS [identifier / literal]` (14.9.42) |
| BP-E7 | positioned `DISPLAY` / `ACCEPT` (`LINE`, `POSITION`, `AT`) | RM/COBOL, Micro Focus | 85, 2002 | no: RM's `LINE ... POSITION` form does not appear (`AT rrcc` not checked) Since 2026-10-01 the statement also takes the screen entry's AUTO (AUTO-SKIP), SECURE, REQUIRED (EMPTY-CHECK), FULL (LENGTH-CHECK), UNDERLINE, HIGHLIGHT and LOWLIGHT, as Micro Focus and RM write them (abrignoli_COBSOFT's `with update auto-skip`; free/posauto, ISSUES-120) |
| BP-E8 | hexadecimal literals `X"..."` | the Stage 1 extension majesty uses | 85 | yes, from 2002 |
| BP-E9 | `CALL ... BY VALUE`, `CALL ... RETURNING` (the seam to C) | C-ABI implementor module | 85 | yes, from 2002 |
| BP-E10 | `SCREEN SECTION` | Micro Focus | 85 | yes, from 2002 |
| BP-E11 | free-form source | GnuCOBOL / majesty | 85 | yes, free-form reference format (2002 6.3) |
| BP-E12 | `ORGANIZATION LINE SEQUENTIAL` | Micro Focus, GnuCOBOL | 85, 2002 | yes, but only from 2023 |
| BP-E13 | `_` in a user-defined word | GnuCOBOL / majesty | 85, 2002 | no: letters, digits and hyphens |
| BP-E14 | an ADD, SUBTRACT, MULTIPLY or DIVIDE whose composite of operands is 19-31 digits | majesty's dist01 (one SUBTRACT, 15 integer digits and 4 decimals) | 85 | 2002 allows 31 (14.7.7 rule 2); 1985 says 18. Taken, since the values fit the 18-digit arithmetic; past 31 refused in both editions |
| BP-E15 | INITIALIZE of an item that is or contains an OCCURS DEPENDING ON table | majesty's gl008, gl034, gl040 (and tests/free/odo, their shape) | 85 | X3.23-1985 INITIALIZE syntax rule 4 forbids it; 2002 allows it (2023 14.9.20.4 GR 8). Taken, the table unrolled to its maximum as before |
| BP-E16 | a RECORD KEY or ALTERNATE RECORD KEY that is not alphanumeric or national | the Open Systems suite (13 files) | 85, 2002 | both editions' key rule 2 asks for alphanumeric; taken, the key ordered by its bytes, as GnuCOBOL does |
| BP-E17 | a FILE STATUS item that is not alphanumeric (PIC 99) | none in the corpora | 85, 2002 | FILE STATUS rule 2 asks for two alphanumeric characters; a two-digit numeric one is taken |
| BP-E18 | READ without AT END, or a keyed statement without INVALID KEY, and no USE procedure for the file | the Open Systems suite (8) | 85 | X3.23-1985 requires the phrase then (READ rule 2 and its keyed siblings); the condition goes to the FILE STATUS, or stops the run |
| BP-E19 | RESERVE, BLOCK CONTAINS or RECORD CONTAINS on a LINE SEQUENTIAL file | majesty's jerm (RECORD CONTAINS) | 2002 | 2023 excludes them (12.4.5.2 rule 12, 13.4.5.3 rule 4); taken, with no effect on the lines |
| BP-E20 | a literal of more than 160 character positions | the NIST SQL suite (yts750, 255 positions) | 85, 2002 | 1985 and 2002 allow 1 through 160; 2014 and 2023 allow 8,191. Taken up to 8,191; past that refused |
| BP-E21 | EXIT PROGRAM followed by more statements in its sentence | the NIST SQL suite (dml116s: EXIT PROGRAM, STOP RUN) | 85 | X3.23-1985 EXIT PROGRAM syntax rule 1 makes it the last; 2002 dropped the rule. Taken, run as 2002 runs it |
| BP-E22 | a separator comma or semicolon with no space after it (`"...",SQL-COD`) | the NIST SQL suite (yts775) | 85, 2002 | the standard's separator comma is followed by a space; taken as a separator. A comma between digits is still the decimal point under DECIMAL-POINT IS COMMA |
| BP-E23 | a condition-name on a group holding items of a usage other than DISPLAY, or JUSTIFIED or SYNCHRONIZED ones | majesty's GnuCOBOL-era copybooks (`88 ... VALUE HIGH-VALUES` end-of-file flags over packed fields), changed to conform in majesty 1dfaa92; tests/free/copybook keeps the shape | 85, 2002 | X3.23-1985 VI-21 general rule 2c and 2023 13.16.3 rule 24c and d keep it off; taken, the group compared as its bytes (ISSUES-118) |
| BP-E24 | comment-entries (`AUTHOR.`, `DATE-WRITTEN.`, ...) under -std=2002 | GnuCOBOL programs that carry them beside a 2002 feature: seventeen in X-COBOL, refused under either standard before | 2002 | deleted by 2002 (F.1); taken as comments, as 85 takes them (BP-O2), by the user's ruling of 2026-10-01 (ISSUES-120) |
| BP-E25 | a constant entry without AS (`01 width CONSTANT 20.`) | GnuCOBOL; two X-COBOL programs | 2002 | 2002 13.9 and 2023 13.10 write CONSTANT AS; taken (ISSUES-120) |
| BP-E26 | a level 78 constant-name (`78 width VALUE 20.`), Micro Focus's | fifteen X-COBOL programs in four projects; eleven compile with it | 85, 2002 | the standard's constant entry is `01 name CONSTANT AS` (2002 13.9). Taken by Micro Focus's rules (its VALUE clause, format 3): a literal keeps its class; an expression is an integer, strictly left to right, with + - * / and the bitwise AND, OR, EXCLUSIVE OR, NOT; LENGTH OF a literal or a data item. NEXT, START OF, DATE-COMPILED and the boolean values are refused as not implemented (ISSUES-120) |
| BP-E27 | FUNCTION TRIM, COBOL 2014's (2023 15.96) | six X-COBOL programs; IBM, Micro Focus and GnuCOBOL all have it | 85, 2002 | beyond both editions; taken, with 2023's characters to delete (docs/conformance/functions.md). The other 2014 functions are still refused naming the edition (ISSUES-120) |
| BP-E28 | ANY LENGTH in an outermost program | X-COBOL's RSS reader and roguelike (logger, command-line-parser) | 2002 | 2023 13.18.2.3 rule 2 keeps it to functions and contained programs, since a plain CALL need not carry lengths; this compiler's CALL does (cob_call_lens), so it is taken, as Micro Focus and GnuCOBOL take it. A caller compiled -std=85 or C passes none, and the run stops naming the program (ISSUES-120) |
| BP-E29 | ROUNDED MODE IS mode, COBOL 2014's (2023 14.7.4) | X-COBOL (a report program); majesty's gl008 had NEAREST-EVEN, rewritten in 85 arithmetic 2026-08-30 | 85, 2002 | beyond both editions; taken, all eight modes (docs/conformance/arithmetic.md) (ISSUES-120) |
| BP-E30 | a `$SET` directive line, Micro Focus's (`$` in the indicator column; in free form the first non-blank, followed by a letter) | abrignoli_COBSOFT, 45 programs in X-COBOL, each beginning `$set sourceformat"free"` | 85, 2002 | SOURCEFORMAT"FREE"/"FIXED" (or `(FREE)`) switch the reference format as `>>SOURCE FORMAT` does; listing directives (LIST, FORM, ECHO, XREF, SETTINGS, WARNING and their NO forms, ...) have no effect, nor have LINKCOUNT, KEYCOMPRESS and GNT (a table's size, the index files' compression, the output's name); any other directive, and `$IF`/`$DISPLAY` lines, are refused by name, so nothing that changes a program's meaning is dropped (ISSUES-120) |
| BP-E31 | `DISPLAY ... UPON ENVIRONMENT-NAME` / `ENVIRONMENT-VALUE`, `ACCEPT ... FROM ENVIRONMENT-VALUE`, `ACCEPT ... FROM ENVIRONMENT name`, with ON EXCEPTION | X/Open and Micro Focus: abrignoli_COBSOFT (COMPUTERNAME), debinix_openjensen (the one-step form, 9 programs) | 85, 2002 | taken: MF's ACCEPT rules 8 and 56, DISPLAY rules 6-9 -- the exception when no name is chosen or no such variable, a value set with its trailing spaces; the guest libc has no setenv, so a value set is kept in a table the run unit reads first. free/envvar (GnuCOBOL differs, docs/oracles.md) (ISSUES-120) |
| BP-E33 | the SHARING and LOCK MODE clauses of the file control entry (2002 12.4.5.15, 12.4.5.9) under -std=85 | majesty: `SHARING WITH ALL OTHER` in five ledger programs and tests/fixed/lineseq, written for GnuCOBOL, which takes the clause in every dialect | 85 | taken with their 2002 meaning (docs/conformance/locking.md); the statement phrases (OPEN SHARING, the LOCK phrases, RETRY) stay 2002-only, refused under -std=85 naming the switch (bad/sharing-std85 is the OPEN phrase, bad/retry-std85) |
| BP-E32 | `ACCEPT ... FROM LINES`, `ACCEPT ... FROM COLUMNS` | X/Open: ACAS (ISSUES-124) | 85, 2002 | taken: the terminal's size from the term service, 24 by 80 when there is none; free/mf-scrdims (GnuCOBOL stops without a terminal, docs/oracles.md) |
| BP-E34 | a user-defined word longer than its edition allows: 30 characters in COBOL 85 (X3.23-1985 IV-5, 4.2.2.1), 31 in 2002 and 2014 (2002 8.3.1.1), 63 in 2023 (2023 8.3.2.1) | majesty: names of 31 to 33 characters under -std=85 (gl008, gl036, glacpost, dist01); ACAS, 31 | 85, 2002, 2014 | taken up to 63, GnuCOBOL's limit in every dialect; past 63, which no edition allows, refused (bad/word-too-long). Found writing the COBOL manual (2026-12-14): until then no length was checked at all |


## Class D — a dialect's own forms (`-dialect=mf`)

Class E points are always taken: each is an extension that changes no
standard program's meaning.  Class D points are a dialect's, taken only
under its switch, and each is checked against that dialect's own
reference -- for Micro Focus, the Visual COBOL 8.0 language reference
(docs/oracles.md has where it is kept).  Without the switch each is
refused, the message naming `-dialect=mf`.  Tests named `mf-*` compile
under the switch, their oracle GnuCOBOL's `-std=mf`.

| id | construct | seen in | MF reference | here |
|---|---|---|---|---|
| BP-D1 | a file-control entry without the FILE-CONTROL paragraph header, or without the INPUT-OUTPUT SECTION header too (SELECT straight after SPECIAL-NAMES) | abrignoli_COBSOFT, 29 programs in X-COBOL | the File-Control paragraph's format brackets its header as MF's; the INPUT-OUTPUT SECTION header is not marked, but MF practice leaves it out with the other | taken: free/mf-selectbare (neither header), free/mf-selectnofc (the section's only), both identical to GnuCOBOL -std=mf; refused without the switch: bad/select-nofc (ISSUES-120) |
| BP-D2 | a split key written `RECORD KEY IS name = data-name ...` (or the ALTERNATE RECORD KEY so) | abrignoli_COBSOFT's indexed files, keyed on company, branch and country | SELECT rules 22, 23, 41: the key is its parts' concatenation; any category, treated as alphanumeric | the spelling of 2002's standard `SOURCE IS` (12.3.4.12, implemented with it), parts of any category: free/mf-splitkey, identical to GnuCOBOL -std=mf; refused without the switch: bad/splitkey-nodialect; docs/indexed.md has how it is kept (ISSUES-120) |
| BP-D3 | STOP RUN followed by more statements of its sentence | abrignoli_COBSOFT, 9 programs | STOP rule 4: not enforced by MF; statements after STOP RUN in the same sentence are compiled but never run | taken under the switch; what follows compiles and never runs: free/mf-stopexit, identical to GnuCOBOL -std=mf; without it, the standard refusal stands (bad/stop-not-last, bad/std2002-stop-not-last) (ISSUES-120) |
| BP-D4 | EXIT not a sentence by itself, alone in its paragraph | abrignoli_COBSOFT (`exit program stop run exit.`); ve3wwg_cobcurses (12 programs) | EXIT rules 1-2: "This rule is not enforced" | taken under the switch, the EXIT a no-op: free/mf-stopexit, identical to GnuCOBOL -std=mf; without it, the standard refusal stands (bad/exit-not-alone) (ISSUES-120) |
| BP-D5 | file description entries without the FILE SECTION header, first in the DATA DIVISION | abrignoli_COBSOFT, 29 programs (their FDs by COPY) | not marked optional in the reference (its File Section page puts the header first); MF practice leaves it out -- the user's ruling, 2026-10-01, as BP-D1's section header | taken under the switch: free/mf-nofilesec, identical to GnuCOBOL -std=mf; refused without it: bad/fd-no-section. Only first in the division; an FD after another section is refused as before (ISSUES-120) |
| BP-D6 | ASSIGN TO a data-name declared nowhere | abrignoli_COBSOFT, 11 programs (`assign to disk wid-pd00100`, a path STRINGed into it before the OPEN) | SELECT rule 4: a data-name the program never declares is declared implicitly, alphanumeric, as long as the longest file-name allowed | taken under the switch, a WORKING-STORAGE item PIC X(1024) -- **ruling**: the reference leaves the size to the operating system; GnuCOBOL makes it 4095. free/mf-assignimp, identical to GnuCOBOL -std=mf but for the length, which it does not show; refused without the switch, naming it: bad/assign-undeclared (ISSUES-120) |
| BP-D7 | a VALUE literal longer than its alphanumeric item | abrignoli_COBSOFT's CSW00900 copybook, a 19-character CNPJ mask in a PIC X(18) (12 programs) | VALUE rule 3 forbids it, as the standard does -- the reference gives no ground; **the user's ruling (2026-10-01)**: taken under the switch, cut on the right (JUSTIFIED does not change it, 2023 13.18.63.4 rule 7), and always warned, not only under -warn-extensions | free/mf-valtrunc, identical to GnuCOBOL -std=mf, which warns as well; refused without the switch: bad/value-too-long (ISSUES-120) |
| BP-D8 | `ASSIGN TO DISK` with nothing named, and the FD's `VALUE OF FILE-ID` naming the file, by a literal or an item | a program written for Micro Focus's compiler (ISSUES-187) | SELECT rule 8; VALUE OF rules 1, 2 and 5, general rule 2: the FILE-ID names the file over ASSIGN, and with neither the name is the file-name | free/mf-fileid. GnuCOBOL -std=mf keeps ASSIGN's literal when both are given, against rule 5: its output is in .oracle-expected. Another VALUE OF is documentary (general rule 1), under 2002 too. Refused without the switch: bad/file-id-85 |
| BP-D9 | a REDEFINES larger than what it redefines, below level 01 | a program written for Micro Focus's compiler (ISSUES-187) | REDEFINES general rule 2: storage is reserved for the largest | what follows starts past the largest: free/mf-redeflarger, identical to GnuCOBOL -std=mf; refused without it: bad/redefines-larger |
| BP-D10 | `SELECT NOT OPTIONAL` | a program written for Micro Focus's compiler (ISSUES-187) | SELECT rule 5: it matters to OPEN I-O only, where Micro Focus otherwise creates the file | no effect: a file is not optional here unless it says so |
| BP-D11 | `READ ... [WITH] IGNORE LOCK` | a program written for Micro Focus's compiler (ISSUES-187) | READ general rule 28 | 2002's IGNORING LOCK, under -std=85 as well: free/mf-fileid |
| BP-D12 | a colour of 8 to 15 | a program written for Micro Focus's compiler (ISSUES-187) | FOREGROUND-COLOR general rule 2, BACKGROUND-COLOR rule 4 and its general rules: the colour less 8, with HIGHLIGHT or BLINK | free/mf-colour; literals only. Refused without the switch: bad/colour-15 |
| BP-D13 | Ctrl-Z padding at the end of a source or copybook | a program written for Micro Focus's compiler (ISSUES-187) | none: CP/M and MS-DOS editors filled a file's last block with it | the file ends there, if nothing but padding follows: fixed/mf-ctrlz; refused without the switch: bad/ctrl-z |

Not points, recorded here:

| construct | note |
|---|---|
| the device word in `ASSIGN` (`RANDOM`, `PRINT`, `DISK`) | not an extension: `ASSIGN TO device-name` is standard syntax in 1985 and 2023 (12.4.5), and device-names are implementor-defined; RM's names are this implementation's choice |
| a BY REFERENCE function argument described differently from its parameter but stored identically (`PIC S9(8) COMP-5` and `SIGNED-INT`) | GnuCOBOL / majesty's `holidays`; 14.8.2.3 requires the same USAGE and PICTURE; taken for two's-complement binary integers of equal size and signedness only (docs/functions.md) |

Checked 2026-09-28 against ISO/IEC 1989:2023 (a licensed copy, held
outside the tree; clause numbers are 2023's). The column used to say
"COBOL 2002" from general knowledge. Re-checked against ISO/IEC
1989:2002 the same day, once it was held: every answer is the same for
2002 (free-form reference format 6.3, `STOP RUN WITH ... STATUS`
14.8.38, `BINARY-CHAR`, `POINTER`, `BY VALUE`, the floating types, no
`COMP-5` or `COMP-1`), except `LINE SEQUENTIAL`, which 2002 does not
have and 2023 does.

**What 2023 marks archaic or obsolete** (its Annex F), for the day a
2023 switch needs points of its own: archaic, `EXIT PROGRAM` and `NEXT
SENTENCE`; obsolete, `MOVE ALL "digits"` to an integer item, and the
fixed-form continuation indicator (a hyphen in column 7), on which every
fixed-format program in the preserved corpora relies. 2023 also removed
`CLOSE ... WITH LOCK` and its status 38, both implemented here, and
with them (Annex E.2 item 1) the continuation of a word across fixed-form
lines, `CALL ... ON OVERFLOW`, and a figurative constant moved to a
numeric or numeric-edited item -- except `ALL` with a literal of digits
to an integer item, which 2023 keeps as obsolete (BP-O9's case, now only for
integers). docs/standards.md, "Later revisions", has the survey.

Under -std=2014 (2026-10-07) BP-E27 and BP-E29 are the language and
raise no warning; under -std=85 and -std=2002 they stay class E.

## Class R — removed by COBOL 2023 (`-std=2023` refuses them)

ISO/IEC 1989:2023 Annex E.2 item 1 removed seven elements that 2014 had
not marked obsolete, and item 21 four it had. Each is the language under
`-std=85`, `-std=2002` and `-std=2014`, taken silently (no flag warns of
a standard form), and refused under `-std=2023`, the message naming
`-std=2014`. Audited 2026-10-07 (standard-queue item 30; the 2023
page, docs/conformance/edition-2023.md, has the rest of E.2).

| id | construct | effect here |
|---|---|---|
| BP-R1 | a COBOL word continued across fixed-form lines (a hyphen in column 7 joining two word halves) | taken: the halves joined (reader.h); a literal continued is still the language. fixed/wordcont; bad/std2023-word-continuation |
| BP-R2 | `CALL ... ON OVERFLOW` | taken as ON EXCEPTION. 2014/removed2023; bad/std2023-call-overflow |
| BP-R3 | `CLOSE ... WITH LOCK`, and I-O status 38 on a later OPEN | taken (io-statements.md). 2014/removed2023; bad/std2023-close-lock |
| BP-R4 | a COPY REPLACING operand that is a word, an identifier or a literal, not ==pseudo-text== | taken as pseudo-text of one text-word (copy.md). 2014/removed2023; bad/std2023-copy-word |
| BP-R5 | `EXIT FUNCTION` (and `EXIT METHOD`, object orientation's, out of scope) | EXIT FUNCTION taken as a function's GOBACK (implemented with the point: it was not before). 2014/removed2023; bad/std2023-exit-function |
| (no point) | the figurative constants SPACE, QUOTE, HIGH-VALUE, LOW-VALUE and ALL literal moved to a numeric or numeric-edited item (item 1; QUOTE was item 21's) | **refused** under every edition already, by the compiler's ruling (move.md rule 5); ALL digits to an integer item stays BP-O9 |
| (no point) | FLAG-85, FLAG-NATIVE-ARITHMETIC, ARITHMETIC IS STANDARD (item 21) | not implemented under any edition (directives.md, options.md) |

## Dialect behaviours (no point: nothing is refused)

Three screen behaviours where the text and the dialects count differently
(docs/conformance/screen.md; standard-queue item 50, 2026-10-07). The text's
reading is the default; under `-dialect=gnucobol` or `-dialect=mf` the
dialect's, so a program written for either sees what it expects. No
behaviour point: both forms compile, the switch chooses the count.

| behaviour | the text (default) | -dialect=gnucobol / -dialect=mf |
|---|---|---|
| BLANK SCREEN during an ACCEPT (13.18.7.3 rule 5) | ignored: the ACCEPT paints without clearing | the screen is cleared on the ACCEPT too |
| COLUMN PLUS n (13.18.14.4 rule 15) | PLUS 1 is immediately after the item before: n - 1 blank columns; on another line, still from that item's end | n blank columns; from column 1 on another line |
| the CRT STATUS item (12.3.7.3 rule 30) | an alphanumeric item of four characters | PIC 9(4) as well; Micro Focus's three-byte item under -dialect=mf alone |

## Class G — GnuCOBOL's own forms (`-dialect=gnucobol`)

Forms only GnuCOBOL has -- neither the standard's nor X/Open's nor
Micro Focus's -- met in programs written for it (ACAS, cobol
ISSUES-124).  Taken only under `-dialect=gnucobol`, never by default;
without the switch each is refused, the message naming it.  Tests named
`gnu-*` compile under the switch, their oracle GnuCOBOL's default
dialect; `bad/` holds each point's refusal.

| id | construct | seen in | here |
|---|---|---|---|
| BP-G1 | `SET ENVIRONMENT name TO value` | ACAS: COB_SCREEN_EXCEPTIONS, COB_SCREEN_ESC (25 programs) | taken: name and value without trailing spaces, as GnuCOBOL takes them, kept in the run unit's table where ACCEPT ... FROM ENVIRONMENT (BP-E31) reads first; no setenv. free/gnu-setenv (identical to GnuCOBOL); refused without the switch: bad/set-environment (ISSUES-124) |
| BP-G2 | `COB-CRT-STATUS`, used and declared by no one | ACAS: tested against COB-SCR-ESC after its prompts (14 programs) | taken: an implicit WORKING-STORAGE item PIC 9(4), declared under the switch whether used or not (as GnuCOBOL does), and the CRT STATUS item when SPECIAL-NAMES names none. free/gnu-crtstatus (0000 after Enter, 2005 after Escape; no oracle, screens need a tty); without the switch the refusal names it: bad/cob-crt-status (ISSUES-124) |
| BP-G3 | `ACCEPT screen-name WITH UPDATE` | ACAS: sl180 (its screen's fields are all USING already) | taken: for that ACCEPT the screen's TO fields start from their items' current values, as USING fields do (a runtime flag the ACCEPT clears); other WITH phrases on a screen ACCEPT are refused as not implemented. Micro Focus's UPDATE belongs to ACCEPT of an item. free/gnu-scrupdate (no oracle), bad/accept-screen-update (ISSUES-124) |
| BP-G4 | a named screen item with a PICTURE and no FROM, TO or USING, used as its own storage | ACAS: sys002 MOVEs to `screen-nos` | taken: a WORKING-STORAGE item of its name and picture, the slot USING it, as GnuCOBOL gives every screen item storage. Not Micro Focus's: its screen PICTURE clause requires FROM, TO or USING (rule 2), so not under -dialect=mf. free/gnu-scritem (no oracle), bad/screen-item-storage (ISSUES-124) |
| BP-G5 | a FROM, TO or USING screen item with no PICTURE | ACAS: sys002's `using SL-VAT-Printed` | taken: the field takes its item's PICTURE, as GnuCOBOL 3.2 and 4.0 do; refused for a reference-modified part. 2023 13.17.3 rule 7 wants the PICTURE, and Micro Focus's reference does not offer the omission, so not under -dialect=mf. free/gnu-scrnopic (no oracle), bad/screen-slot-no-pic (ISSUES-124) |
| BP-G6 | a WITH phrase on DISPLAY or ACCEPT of a screen-name | ACAS: sys002's `display user-data at 0101 with foreground-color 2` | read and ignored, as GnuCOBOL ignores it (none of it reaches its screen calls); UPDATE among its words is BP-G3. The standard's screen formats have no WITH, nor Micro Focus's format 2 (its WITH is format 3's, of an item). free/gnu-scrwith (no oracle), bad/screen-with (ISSUES-124) |
| BP-G7 | CALL "C$JUSTIFY" USING item ["L"/"R"/"C"] | ACAS: irs060 centres a client name | ACUCOBOL's library routine, which GnuCOBOL carries: done in place (cob_c_justify), since it needs the item's length, which a plain CALL does not pass. Without -dialect=gnucobol it is an ordinary CALL of a program of that name (ISSUES-124) |

## Adding a point

1. Pick the next id in its class and add it to the enum and `g_bp[]`
   table in `src/s32-cobc.c`, with a message that says what changed and
   what to do instead.
2. Call `bp()` at the site. Put the call before any early return, so a
   path that returns first (BP-M2 sits above the ODO-source path in
   `emit_move` for that reason) still reports.
3. Add a row here.
4. Extend `tests/warn/every-point.cbl` and its `.expected`. Gate 4 of
   `tests/run-tests.sh` requires the exact set of ids under `-warn-74`
   and no stderr at all without it; `tests/warn/clean-85.cbl` holds the
   near-misses that must stay silent.

When this landed, Gate 4 was mutation-tested both ways: a compiler with
BP-M2's call removed fails on the id set, and one that warns without the
flag fails the silence check.

## Not yet checked

- CCVS-85 is the heaviest user of class O constructs. Its corpus is not
  on the Lenovo, so "CCVS output unchanged by the registry" rests on the
  byte-identical suite, not on a CCVS run. Run `tests/ccvs-run.sh`
  where the corpus lives.

## Audit: the Open Systems suite (2026-09-27)

All 229 sources of the 1978-83 RM/COBOL suite (`~/open`), compiled
under `-warn-74`. 217 compile; the other 12 fail identically without
the registry (eleven need `TG*SORT` copybooks that live outside their
module's directory, and `pa/SPACHKR` is a copybook fragment, not a
program).

| id | occurrences | programs |
|---|---|---|
| BP-M1 | 0 | 0 |
| BP-M2 | 0 | 0 |
| BP-O1 `ALTER` | 253 | 11 |
| BP-O2 comment-entries | 423 | 217 |
| BP-O6 `LABEL RECORDS` | 399 | 214 |
| the rest | 0 | 0 |

**No program meets a class M point**, so nothing in the suite computes
differently under the 85 rules it is compiled with. What it carries
instead is class O, and in the proportions to expect of 74-era code:
comment-entries and `LABEL RECORDS` nearly everywhere, and `ALTER`
concentrated in 11 programs. BP-M1 is still matched by symbol only, so
a bound reached through `REDEFINES` would not have been seen.

Re-run 2026-09-28 when BP-O9 to BP-O12 were added (ISSUES-47): none of
the four occurs anywhere in the suite -- no `MOVE ALL` to a numeric
item, no `RERUN` or `MULTIPLE FILE TAPE`, no debugging line. By then
227 of the 228 programs compiled (only `in/CPINVBIL`, whose `sexinv`
copybook is not in the tree, did not), so the older counts above have
grown with them: BP-O2 443, BP-O6 412, BP-N1 5.

Under -std=2002 the class O points BP-O1 to BP-O11, except BP-O9, are
errors, not warnings: COBOL 2002 deleted those elements (ISO/IEC
1989:2002 F.1), so a 2002 program cannot use them (cobol ISSUES-115).
BP-O9 stays a warning because 2023 permits an ALL literal of digits to
an integer item again.
