# dBase III Clone: Open Issues & Future Work

This is a *living* planning document. Completed items are summarized at the end.

## 1. Open Bugs (Correctness)

### 1.1 ~~CALCULATE expression capture breaks with macro expansion~~ — RESOLVED
Fixed: expression text is now captured by scanning the raw original input string
(paren-balanced from `token_start+1` to matching `)`) instead of using pointer
arithmetic on `token_start`/`l->p`, which break when the multi-character operator
lookahead in `lex_next` triggers macro expansion as a side effect.
The callback also uses `ast_eval_dynamic()` for consistent macro re-expansion.

### 1.2 ~~String Concatenation Drop~~ — RESOLVED
Fixed: string concatenation (`+` and `-`) now truncates to fill the 255-byte
buffer instead of dropping the right operand entirely.

### 1.3 ~~Hardcoded Date in dbf_create~~ — RESOLVED
Fixed: `dbf_create()` now uses `time()`/`localtime()` for the file header date.

## 2. Behavior Regressions / Architecture Follow-ups

These are potential behavior shifts introduced by AST-based evaluation and
lexer changes. Confirm against dBase III expectations.

### 2.1 ~~Macro expansion timing~~ — RESOLVED
Expressions containing `&` now skip AST caching and recompile fresh on every
evaluation via `ast_eval_dynamic()`, matching dBase III/FoxPro semantics.

### 2.2 Array access resolution time — WON'T FIX
`name(...)` becomes array access *only if* the array exists at compile time.
If the array is declared later, the AST remains a function call.
This matches dBase III behavior, which resolves array references at compile time.

### 2.3 ~~AST function-arg parsing limits~~ — RESOLVED
`ast_parse_primary()` now enforces `MAX_FUNC_ARGS` at compile time and handles
`realloc` failure with proper cleanup and "Out of memory" error.

### 2.4 REPLACE Performance & Parsing — RESOLVED
Refactored `cmd_replace()` to parse field/expression pairs once before the record
loop. Expressions pre-compiled to AST (unless they contain `&` macros). Evaluation
inside the loop uses `ast_eval` or `ast_eval_dynamic`. FOR/WHILE clauses also
pre-compiled via `clause_compile()`.

### 2.5 REPLACE Index Inconsistency — RESOLVED
Refactored `cmd_replace()` to use `process_records()` with a `replace_cb`
callback when an explicit scope or FOR/WHILE clause is present. This makes
REPLACE traverse via `controlling_index()` like `COUNT`, `SUM`, `DELETE`, etc.
The default case (implicit NEXT 1, no conditions) still replaces the current
physical record directly, since after `APPEND BLANK` the index cursor and
physical cursor may diverge.

### 2.6 Recursive prog_run — RESOLVED
Wrapped the main while loop in `for(;;)` and replaced the recursive tail call
after `pop_frame()` with `continue`. Deep DO call chains no longer accumulate
host C stack frames.

## 3. Polish & Completeness (Open)

### 3.1 ~~Error handling completeness~~ — MOSTLY RESOLVED
~40 runtime error sites converted from bare `printf()` to `prog_error()` /
`prog_error_fmt()`, routing through the ON ERROR handler. Added standard
dBase III error codes: ERR_UNIQUE (143), ERR_CANNOT_CREATE (110),
ERR_CANNOT_OPEN (111), ERR_ALIAS_NOT_FOUND (128), ERR_TOO_MANY_VARS (18),
ERR_OUT_OF_MEMORY (22), ERR_STACK_OVERFLOW (24). Fixed ON ERROR handler to
run synchronously via `prog_call_sync()`. UNIQUE violations, file I/O
failures, record-range errors, and division by zero are all now catchable.
Remaining: syntax/parsing errors, interactive-mode restrictions, SET
validation, and menu/popup definition errors still use direct `printf()`
(these are not catchable in real dBase III either).

### 3.2 ~~LIST STRUCTURE / COPY STRUCTURE EXTENDED~~ — RESOLVED
`LIST STRUCTURE` now works (same output as `DISPLAY STRUCTURE`).
`COPY STRUCTURE EXTENDED TO <filename>` creates a DBF with fields
FIELD_NAME (C,10), FIELD_TYPE (C,1), FIELD_LEN (N,3,0), FIELD_DEC (N,3,0),
one record per source field. Used for dynamic schema operations.

### 3.3 ~~SAVE SCREEN / RESTORE SCREEN~~ — RESOLVED
Implemented via host-side screen buffer stack in the term service. Two new
term opcodes (`SAVE_SCREEN`, `RESTORE_SCREEN`) push/pop screen snapshots
in the emulator. The emulator maintains a shadow buffer tracking all
`PUTC`/`PUTS`/`CLEAR`/`MOVE_CURSOR`/`SET_ATTR`/`SET_COLOR` operations.
Supports up to 8 levels of nesting. Restore repaints via ANSI escapes with
minimal redundancy (skips default-attribute spaces, batches attribute changes).

### 3.4 ~~REPLICATE Off-by-one~~ — RESOLVED
Fixed: `fn_replicate` now allows up to 255 characters (was 254 due to
off-by-one in buffer size check).

### 3.5 ~~dbf_memo_read Wasteful I/O~~ — RESOLVED
Fixed: `dbf_memo_read()` now stops reading once the destination buffer is
full instead of continuing to scan for the 0x1A terminator.

### 3.6 ~~Large Stack Allocations (REPORT FORM)~~ — RESOLVED
Fixed: `cmd_report_form` now heap-allocates `frm_def_t` (~14KB) instead of
placing it on the stack.

### 3.7 AST Constant Folding — WON'T FIX
Real dBase expressions are nearly all field/variable references and function
calls. Pure constant subexpressions are extremely rare in practice. The
significant win (compile once, evaluate many) was already captured in 2.4.

---

## 6. February 2026 Review II: Problems & Opportunities

### 6.1 ~~Broken Numeric Indexes~~ — RESOLVED
Fixed: numeric index keys are now canonicalized to a fixed-width sortable
encoding (transformed IEEE-754 hex) instead of variable-length display strings.
This restores correct numeric ordering under `memcmp` and keeps key width stable.

### 6.2 ~~Incorrect Numeric Semantics in `SORT`~~ — RESOLVED
Fixed: `SORT` now derives type-aware keys for numeric/date fields using the
same canonical key formatter as indexing. Numeric sorts are now true numeric
order across sign boundaries (e.g., `-10 < -1 < 1 < 10`) rather than raw
ASCII field-text order.

### 6.3 ~~UDF Host Stack Recursion~~ — MITIGATED
Fixed hard-failure path: recursive UDF calls now fail with a controlled
`ERR_STACK_OVERFLOW` (`*** UDF recursion overflow ...`) instead of crashing
the VM stack. Added `test_udf_overflow` regression coverage.

Additional hardening:

- moved function-call argument arrays in `expr.c` / `ast.c` from stack to heap
- restored UDF state cleanly on callback setup failure (no leaked UDF state)
- improved UDF callback error propagation so execution errors are not reported
  as `Unknown function`

Current behavior: recursion is bounded by a conservative UDF callback nesting
guard to stay within SLOW-32 stack constraints.

### 6.4 ~~String Concatenation `-` Compatibility Candidate~~ — RESOLVED
Fixed: string `-` now uses Clipper/FoxPro-leaning trim-concat semantics:
trim trailing spaces from the left operand, append the right operand, then
append the trimmed spaces to preserve total width (subject to 255-byte cap).
Implemented in both expression evaluators (`expr.c` and `ast.c`) with
regression coverage (`test_string_minus_ast`) and updated expression expected
output.

### 6.5 ~~Index Key Volatility~~ — RESOLVED
Fixed: date index keys now use canonical DBF format (`YYYYMMDD`) internally
for both index build/maintenance and `SEEK` key generation. Index behavior is
now independent of `SET DATE` display format.

### 6.6 ~~Index AST Caching~~ — RESOLVED
Implemented: each index now caches a compiled key-expression AST when safe
(no `&` macro in expression). Index build and key-maintenance paths evaluate
through `ast_eval` when cached, falling back to dynamic string evaluation for
macroized expressions. Cached AST is refreshed on index rebuild/open and freed
on close.

### 6.7 ~~Standard-Compliant Index Keys~~ — RESOLVED (Superseded)
Resolved by the 6.1/6.5 fixes:

- Numeric index keys now use a fixed-width sortable binary-safe encoding
  (transformed IEEE-754), preserving numeric order under `memcmp`.
- Date index keys now use canonical `YYYYMMDD` internally (equivalent ordering
  behavior to `DTOS()`), independent of `SET DATE`.

## 4. Test Coverage Gaps

### 4.1 Missing scenarios — MOSTLY RESOLVED
Added tests: `test_edge_fio` (FWRITE/FREAD zero/negative/invalid),
`test_edge_arrays` (boundary conditions, STORE without index),
`test_edge_varstore` (full store + DECLARE), `test_edge_calc_macro`
(CALCULATE with `&macro` expressions, nested parens).
Remaining: binary data in FREAD/FWRITE (NUL bytes truncate due to string
representation — known limitation, not testable via dBase strings).

### 4.2 ~~Fragile tests~~ — NOT AN ISSUE
`test_dir_services` already uses relative comparisons (`ADIR() > ADIR("*.PRG")`,
`ADIR("*.PRG") > 0`, `ADIR("*.ZZZ") = 0`) and committed test fixtures. No
absolute paths or brittle file counts.

---

## 5. Completed Summary (High Level)

Major completed areas (not exhaustive):

- Memo fields (.DBT) read/write, COPY/APPEND/SORT, ZAP reset
- EDIT/BROWSE full-screen editor (with no-term fallback)
- INKEY/LASTKEY/READKEY + key handlers (SET/ON KEY)
- TEXT...ENDTEXT
- SCATTER/GATHER
- CALCULATE
- Menu system: @PROMPT/MENU TO, DEFINE POPUP/BAR, DEFINE MENU/PAD, ACTIVATE,
  ON SELECTION callbacks
- AST-based expression parsing/evaluation (FOR/WHILE/FILTER/VALID/WHEN)
- Eval-time macro expansion for `&var` expressions (detect-and-recompile)
- ADIR wildcard globbing
- UNIQUE indexes and two-phase constraint checking
- Date arithmetic, path normalization, cross-area cache invalidation
- Stress test suite (strings, recursion, big DB, indexes, work areas)

### Procedure lookup rescanned the source on every UDF call — RESOLVED 2026-09-05

majesty's `run_dbase_s32.sh` took 46 s against 0.26 s for the same books in
COBOL. A native build of the interpreter (host `qsort_r` takes BSD argument
order, so a shim is needed) ran the import in 8.3 s, so the guest was only the
usual ~3.3x of native: the time was the interpreter's own algorithms.

- `find_procedure` walked every line of the current program and then the
  procedure file on every user-function call, copying and macro-expanding each
  line to see whether it began with PROCEDURE or FUNCTION. The import's index
  build evaluates three PAD_ZERO calls per record over 55k records. Now each
  `program_t` builds a name/line table on its first lookup (the text never
  changes after load). Half the native samples were here.
- REPLACE re-read the current record from disk before replacing it, then
  flushed after every field: two seeks, a read, a write and a flush per field,
  eleven fields per record in the merge join. `dbf_read_record` now returns at
  once when asked for the current record while it is dirty (the buffer holds
  exactly those bytes), and `replace_cb` leaves the record dirty unless an
  index is open (the UNIQUE rollback re-reads the disk copy) or the same file
  is open in another work area (which reads the disk; `test_stress_workarea`
  caught this one). Every movement flushes first; the six places in command.c
  that moved to EOF by assigning `current_record` now go through
  `dbf_move_eof`, which flushes -- a bare assignment left the dirty record to
  be written one slot past the end on close (every file grew by one record in
  the first prototype). That hole was latent while nothing was ever dirty at
  SKIP.

Gate: tests 102/102 before and after; majesty's 12 dBASE reports and the
FLATLINE/TXNS/LINES data files and FLATACCT index byte-identical. Runner
46.5 s -> 26.9 s; the REPLACE change is under a second of that on the guest.
What remains is structural: every statement is re-lexed on each execution and
`memvar_find` scans all 256 slots with a case-insensitive compare.

**Second round (2026-09-05, same day):** runner 26.9 s -> 21.8 s, reports and
data files byte-identical, 102/102.
- `push_frame` zeroed the whole 27KB frame (saved_vals, with_args) on every
  call; now the two counters and the two name arrays that readers test.
- A random cache miss read 256 records (64KB) to use one; the activity
  report visits 55k records in index order. A jump now reads 8, a
  sequential miss still the full block (`cache_next`).
- `memvar_find` walked all 256 ~300-byte slots with a case-insensitive
  compare (77KB per lookup; majesty's names mostly share a first letter, so a
  first-byte reject did little). Stored names are upper-case already: the
  query is upper-cased once, each slot carries an FNV hash of its name, and
  the walk stops at a high-water mark maintained on every fill and release.
- APPEND BLANK wrote the blank record and the header count at once, then the
  REPLACEs dirtied it again: one write per record became three (blank,
  header, flush). `dbf_append_blank_ex(db, eager)` keeps the record in the
  buffer and the count for close; `wa_writes_eager()` (index open, or file
  open in another area) is the one rule REPLACE and APPEND now share.
What leads the native profile now is the lexer: every statement is re-lexed
each time it executes.

**Third and fourth rounds (2026-09-05):** runner 21.8 s -> ~17 s.
- `func_call` walked the 124-entry builtin table with strcmp on every call
  (a user-defined function had to miss all of it first): hashed on first use.
- `lexer_init_ext` zeroed 2.4KB per statement and sub-clause, most of it the
  macro stack read only below `macro_depth`: now the token and a few fields.
- Index page cache 64 -> 512 pages (FLATACCT is ~600 pages; every SEEK
  missed on its leaf).
- Compiled-expression cache (`ast_cached` in ast.c, 1024 entries keyed by the
  expression text): `ast_eval_dynamic` no longer compiles, evaluates and frees
  on every call, and IF, RETURN, STORE, SEEK, `?` and assignment -- the fresh
  recursive-descent parse in expr.c on every execution -- go through it
  (`ast_eval_adv` is the advancing form). The two rules from 2.1/2.2 hold:
  text with `&` is never cached; the cache is dropped whenever an array is
  declared or freed (`memvar_array_gen`), because name(...) is an array or a
  call according to what exists at compile time. Trees are never written
  during evaluation, so one tree serves every work-area context.
Gate each round: dbase tests 102/102; majesty's 12 reports, data files and
indexes byte-identical to the previous binary's.

**Fifth round (2026-09-05):** runner 17.1 s -> 15.4 s.
- `dbf_flush_record` synced its own cache and then called
  `area_invalidate_all`, which dropped it again: every REPLACE-then-SKIP loop
  read a full block per record. `area_invalidate_others(filename, db)`.
- Seek elision: `file_pos` plus `last_op` (read/write) skip the `fseek` when
  the stream already sits at the record and the last operation was of the
  same kind (a seek is still needed to switch between reading and writing).
- `prog_run` made its comment / PROCEDURE / IF / CASE / TEXT tests on every
  line on every execution (`line_is_kw` tokenises the line each time).
  `prog_line_kind()` decides once per line (`program_t.kind`), with the same
  predicates in the same relative order; a line holding `&` is classified
  fresh each time because its text can change.

**Sixth round (2026-09-05):** runner 15.4 s -> 13.2 s.
- **The index page cache never worked for a work-area index.** `index_init()`
  sets the capacity, but the command layer never calls it: the slots in
  `areas[]` are zeroed, so `cache_capacity` was 0 and `cache_evict()` freed
  every unpinned page after each fetch -- a SEEK re-read its whole
  root-to-leaf path on every call, and a build evicted as it went. The
  earlier "64 -> 512 pages" change therefore changed nothing.
  `index_cache_setup()` applies the capacity at open (`index_read`) and at
  build. Found by the profile still showing a page read per SEEK on a
  five-page index after that change.
- `is_keyword` measured both strings on every call before comparing (the
  four-character rule); it now rejects on the first letter first, which is
  most calls. `dbf_find_field` likewise (field names are upper-case).

**Seventh round (2026-09-05):** runner 13.2 s -> 12.7 s; native report step
sys time halved.
- Record windows beside the sequential block: a non-sequential read fills the
  aligned 8-record block holding the record into a direct-mapped slot
  (`nwin` = blocks in the file, <= 2048, so <= 4MB); the activity report's
  second pass over an account now hits what the first pass read. (A first
  version with 64 LRU windows gained nothing: an account's history runs to
  thousands of lines and evicted itself.)
- `str_copy` was a byte loop and showed in every profile: length + memcpy.
- `prog_run` ran `prog_preprocess` on every line; both things it does (the
  `&&` comment and `&macro`) start with `&`, so a macro-free line is skipped.

Where it stands: 46.5 s -> 12.7 s over the day, every round gated on
102/102 and byte-identical reports, data files and indexes. What is left is
per-statement: each executed line is copied, classified, dispatched and its
clauses re-lexed (REPLACE re-parses "field WITH" for every record), and every
modified record is written through on its own (one write per record in a
REPLACE-then-SKIP loop, one per APPEND). The next steps of size would be a
parsed-statement cache per line and a write-back cache block; both are
design changes rather than fixes.


### A table had no end byte, and PACK and ZAP left deleted records in the file — RESOLVED 2026-11-15

Found running Teacher's Pet beside its own 1980s build (WordTech Quicksilver
1.2c under a DOS emulator) on the same tables: its index program PACKs every
table, and afterwards ours were the old length with the header's count
lower, the deleted records still on disk past the last live one, and no
0x1A after it.  dBASE III ends a table with 0x1A straight after the last
record and nothing past it; ours never wrote that byte -- not at CREATE,
APPEND, PACK or ZAP -- and PACK and ZAP never shortened the file.  Readers
here go by the header's count, so no answer changed; another program
reading to the end of the file, or anyone looking at it, would find the
records the user had removed.  `dbf_set_end` writes the byte and truncates
after it: at CREATE (after no records), PACK, ZAP, and at close when
records were appended.  Test: tests/test_dbf_end.txt (file lengths and the
last byte through FSEEK/FREAD).

### A 0x1A in a program file was read as program text — RESOLVED 2026-11-15

DOS editors and COPY padded sources out with 0x1A, the end-of-file byte,
and dBASE stops reading a .PRG at the first one.  We read on: Teacher's
Pet's TPSO.PRG, as recovered, ends in a run of them, and both engines
reported "Unrecognized command" on the line after its last statement (45
of the 80 recovered sources carry them).  prog_fgets (program.c) cuts a
line at a 0x1A and ends the file there; the interpreter's loader and
s32-xbc both read through it.  Test: xbc/tests/dosend.prg and dosendp.prg
(text after the padding, which must not run), in the suite and the oracle.

### A field GET wrote its value's string raw: numbers left-justified, indexes not kept — RESOLVED 2026-11-15

Teacher's Pet's System Options screen GETs two N(2) fields; accepting
them unchanged rewrote " 5" as "5 " in the table, where its Quicksilver
build left the record as it was.  get_store_value (screen.c) put
val_to_string's text into the record with dbf_set_field_raw: no field
formatting (a number left-justified, decimals unaligned) and no index
update, so a GET on a key field left its index stale.  It stores through
cmd_api_field_assign now, REPLACE's path.  Test: test_get_field_num (the
record's bytes after READ, kept and typed; the old build fails it).

### A GET on a variable named x never stored; a number read through a GET was ten wide — RESOLVED 2026-11-15

Two defects in the GET path, found by running Teacher's Pet against its
Quicksilver build.  (1) A variable's GET reads and writes through a block,
{|x| IIF(PCOUNT() == 0, <target>, <target> := x)}; a variable named x was
hidden by the parameter, and READ assigned the parameter to itself -- the
variable kept its old value.  MEMVARBLOCK and FIELDBLOCK built their
blocks the same way.  The parameter is _1 now, as Clipper's preprocessor
names it.  (2) The GET editor gave back val_num(atof(buffer)), a number
of no width, so `@ 4,41 SAY T_quar` after a one-column GET printed ten
columns where Quicksilver (and Clipper) print one.  getsys_number_from_text
(getsys.c) sizes the number by the GET's field, for the Get object's
untransform and for the editor alike.  Test: test_get_var.

### A table's last-update date was never changed after CREATE — RESOLVED 2026-11-15

dBASE III stamps the header's date (bytes 1-3, what LUPDATE() reports)
when a table is changed; Teacher's Pet's Quicksilver build does, and a
table ours had written still carried its creation date.  dbf_t.modified is
set by a record write, a count write or a new end; dbf_close stamps today
then.  A table only read keeps its date.  Test: test_dbf_lupdate.

### A numeric GET in the interpreter cleared on the first key, as Clipper's does — RESOLVED 2026-11-15

User ruling (2026-11-15): the interpreter edits as dBASE III does, a
compiled program as Clipper does.  Teacher's Pet's Quicksilver build
shows dBASE III's numeric GET: "1" typed over 0 in "##" shows "10" -- the
old digit stays on the screen past what is typed -- and the value taken
is 1, the field cleared as Clipper clears it.  (A first change took the
"10" on the screen for the value; the next screen, where the program
finds type 1, corrected it.)  So the value is cleared in both engines,
and in the interpreter the old text stays shown past what is typed until
the GET is left or edited otherwise (get_shown).  Test: test_get_overtype
(term service, keys piped, as the INKEY cases; the value is 1).

### Keys typed while a program ran were thrown away; ended input was polled forever — RESOLVED 2026-11-15

SET ESCAPE's check between statements (screen_check_escape) read any key
waiting and, unless it was Esc, discarded it ("can't push back") -- dBASE
keeps type-ahead for the next read.  And once piped input had ended, the
terminal kept reading ready and the check read end of input before every
statement.  A key other than Esc goes to the type-ahead buffer now (as
read_dbase_key translates it, F-keys included), and ended input is not
polled again.  Found running Teacher's Pet in the interpreter with piped
keys, beside its Quicksilver build.  Test: test_typeahead (the old build
loses the key and loops until its timeout).

### Character GETs: a long template widened the field, and the value came back trimmed — RESOLVED 2026-11-15

Teacher's Pet's comment screen GETs SPACE(1) with PICTURE "!A"; its
Quicksilver build leaves the GET as the letter is typed, and Harbour's Get
is one column wide too.  Ours made the field the template's width and
waited for a second key.  And the value went back cut to its last
non-blank: SPACE(3) accepted as it stood came back "" (so `c = " "` was
false and the program took the blank answer for a letter), "ab" typed for
SPACE(5) came back two long.  dBASE III and Clipper keep the GET's width.
The editor clamps a character field to the string when the template is
longer (not under @R, whose literals are not kept); the value is trimmed
only for numbers, dates and logicals; get_text_value pads a string to its
GET's width (line mode's text is the line alone).  Tests:
test_char_get, test_get_var.

### A GET with a template was drawn without its literals until it was reached — RESOLVED 2026-11-15

READ drew each GET's value as it stood; a template's literals appeared
only when the editor reached the field.  Teacher's Pet's new-student
screen, under its Quicksilver build, shows the telephone GET as
"   -    " while the name GETs above it are edited.  get_show_initial
draws a character GET with a template through TRANSFORM (which already
matched Harbour's), as get_show_value does after an edit.  Test:
test_template_get.

### Date and logical field GETs edited raw text; an untouched GET was assigned — RESOLVED 2026-11-15

A field GET on a D or L field was set up as a character GET holding the
raw record text ("19940124").  With the field GET storing through
REPLACE's path (earlier the same day) an accepted date came back blank,
and before it a typed date was lost.  D fields now edit as dates (SET
DATE, ten wide with CENTURY) and L fields as logicals.  And READ assigned
every GET it passed through: a blank "999-9999" telephone field, drawn
"   -    ", was stored as that.  dBASE's READ and Clipper's Get assign
only a GET whose buffer changed; one left as it began is not assigned.
A blank field's value is padded to its width before TRANSFORM draws it.
Tests: test_field_get_kept, test_field_get_typed (both fail on the build
of the day before).

### The printer was the screen — RESOLVED 2026-11-15 (user ruling)

With no SET PRINTER TO file, printed output (SET DEVICE TO PRINTER's
@SAY, ? under SET PRINTER ON, REPORT FORM TO PRINT) went to the console
and landed on the screen among the program's own output, and EJECT wrote
"--- PAGE ---" there.  dBASE sends it to PRN, the printer port.  User
ruling (2026-11-15): the printer is a file, in both engines -- SET
PRINTER TO's, else $XBASE_PRN, else PRN.TXT in the current directory,
made afresh when something is first printed and flushed as it is
written; nothing printed reaches the screen.  This is what lets
Teacher's Pet's reports be held byte for byte to its Quicksilver build's
(dos-monster -prn).  Tests: test_phase2 (reads PRN.TXT back),
test_prn_file ($XBASE_PRN).

The printer's lines (same day): what dBASE sends the port, a new line is
CR LF and EJECT is CR then form feed; ours wrote LF, and form feed then
CR.  printer_put sends CR LF for every new line not already after a CR,
and REPORT FORM TO PRINT is spooled through the printer stream (it wrote
the file itself, LF alone).  Teacher's Pet's student list now prints the
same 3,285 bytes as its Quicksilver build (dos-monster -prn), both
engines.  Tests: test_phase2, test_phase6a (REPORT TO PRINT).

### SCAN and COPY TO walked record numbers under an index — RESOLVED 2026-11-15

dBASE processes a scope in the controlling index's order.  COPY TO (and
its SDF and DELIMITED forms) and SCAN -- the interpreter's and the one
compiled programs use -- stepped record numbers whatever index was in
control; the commands built on process_records did not.  Teacher's Pet's
grade report copies the grades through their period+student+date index
and re-indexes the copy on period+student: under its Quicksilver build
each student's grades come out in date order, here in record order, and
the printer, sent to columns behind its head, overprinted the line.
rec_cursor_first/next (command.c) walk a scope in index order, live, from
the current record (SCAN's step goes from where its body left the
pointer, as dBASE's SKIP does); COPY TO and both SCANs walk with it.
Test: xbc/tests/scanidx.prg (SCAN, SCAN REST, SCAN NEXT, COPY TO, COPY TO
SDF under an index; the old build fails every line), suite and oracle.

### SORT took one key and dropped the rest, a FOR after them too — RESOLVED 2026-11-15

SORT TO file ON f1, f2, f3 FOR cond: the parser read f1, stopped at the
comma, found no FOR there, and sorted every record on f1 alone, saying
nothing.  dBASE III Plus sorts on a list of fields, each with /A /D /C
(/DC together).  Teacher's Pet's progress report sorts its students ON
ST_PE_NUM,ST_LAST,ST_FIRST FOR a name range that, left blank, selects
nobody -- its Quicksilver build prints nothing, and ours printed every
student.  The keys are fixed-width segments compared each with its own
direction and case; equal keys keep their order (qsort is not stable;
the record number breaks the tie); and a SORT that selects nothing makes
its table, empty, where it refused ("No records to sort") and the
program's next USE failed.  Test: xbc/tests/sortkeys.prg (old build fails
every line), suite and oracle.

### Equal keys in an index were in no particular order — RESOLVED 2026-11-15

dBASE's and Clipper's indexes keep equal keys in record order; ours did
not.  (So it was taken to be; dBASE III PLUS itself, run later, keeps them
in the order they came, which INDEX ON and appends make record order --
see "Index files were dBASE III's format but not its trees" below.)  INDEX ON sorted with qsort, which is not stable, and an insert went
ahead of the equal keys already in its leaf.  Teacher's Pet's grade
report copies a student's grades in date order and walks them through an
index on the student alone: under its Quicksilver build the dates come
out in order, here they broke off partway along the line.  The build
breaks ties on the record number, and an insert goes after the equal keys
with smaller record numbers.  (An insert into a run of equal keys that
spans leaves, of a record older than some of them, can still land at the
start of the last leaf's run -- resolved in the next entry.)  The user's ledger reports, run with and
without the change, differ only where equal-key lines were summed in a
different order: "-0.00" became "0.00" on two lines.  Test:
xbc/tests/eqkeys.prg (the old build fails it).

### A run of equal keys across index pages: SEEK found it part-way, a delete missed an entry — RESOLVED 2026-11-15

A page's separator is the first key of the page to its right, so a run of
equal keys a split divided starts in the page LEFT of it.  The search
routed right of the separator: SEEK landed in the run part-way, and
Teacher's Pet's grade report, still after the previous fix, lost a
student's first grades.  Removing an entry routed the same way and missed
one in an earlier page, leaving it in the index; the duplicate check for
UNIQUE looked at one leaf only; and an older record taking a key already
in such a run went to the end of it.  Now the search takes the first page
that can hold the key and goes on into the next leaf when it runs off
the end, a remove tries each child the run spans, the duplicate check
walks the run across leaves, and an insert picks, among the children the
run spans, the last whose first entry is not past its record number.

Its test, xbc/tests/dupspan.prg (2,000 records under three keys, SEEK to
each, every seventh record's key replaced, the order walked), is 4,600
lines, and the interpreter refused it: a program was held to 2,000
lines.  The table grows now, and running out of memory says so.  Under
stage08 the compiled test then ran off its stack -- selfhost ISSUES-119.

### An index was this interpreter's own format: dBASE's and Quicksilver's could not be opened — RESOLVED 2026-11-15 (user ruling)

`.NDX` files were NDX2, a B+ tree of 4 KB pages with leaf links, by the
ruling of 2026-10-29 (REINDEX the interchange).  Teacher's Pet's grade
report then matched its Quicksilver build but for one line, and that line
came from the disc's own GRADES index: 2,557 entries for 2,550 records,
seven records indexed twice.  Quicksilver walked it as it was; we could
only rebuild it.  Asked whether xbase should read and write dBASE III's
format, the user chose read and write.

The pages are dBASE III's now: 512 bytes, a 16-bit key count and items of
(left page, record number, key); an internal key is the last key under
its left page (the separator had been the right page's first key, and
the insert, split, borrow and bulk-build code follow the new rule);
numeric and date keys are IEEE doubles, a date its Julian day (a date had
been its YYYYMMDD, key type 2: gone); the header has the key length,
keys per page and item size, which a reader takes as given (the disc has
items of 20 and 22 bytes for 11- and 13-byte keys).  The file keeps no
leaf links or entry count: opening reads the internal pages level by
level and rebuilds both (in key order since, depth first: dBASE's own
trees are not level -- see below).  DESCENDING and FOR, which dBASE III has not,
sit in header bytes it leaves zero (byte 22, and the FOR after the key
expression's NUL).  NDX2 and NDX1 files are converted when opened.

Held to Quicksilver on Teacher's Pet: its build prints the grade report
from the files xbase writes, both of ours print Quicksilver's from the
disc's damaged ones (26,943 bytes, the repeated grades included), and
after each of 27 edit and report sessions on the disc's files the three
leave indexes that walk the same.  An emptied page there has the count
0x80000000: the count is read, as Quicksilver reads it, by its low 16
bits.  Tests: xbc/tests/ndxkeep.prg (kept up, reopened, against fresh
builds), xbase test_ndx2_convert (tests/ndx2, made by the build before).

### Index files were dBASE III's format but not its trees — RESOLVED 2026-11-15

The user found an unprotected dBASE III PLUS 1.1 (the copies on the
discs are copy-protected, and were left so), and it runs under an
emulated PC: an oracle for the index files themselves.  Its INDEX ON
over 600 records wrote what ours did, byte for byte but for bytes it
never sets.  Kept up through appends and changes, its trees and ours
parted at once, and its own files showed a fault in ours:

- **A dBASE index of about a thousand entries walked out of order.**
  dBASE's INDEX ON fills each page and numbers it as it is finished --
  a leaf, then any internal page that leaf filled -- and at the end
  makes no page for a last child alone at its level: the child goes up
  a level.  At 993 entries of a 6-byte key the root is over an internal
  page of 32 leaves and over one leaf.  Opening rebuilt the leaf chain
  level by level, taking every leaf to be at one depth: 78 entries out
  of order, the last record wrong.  It walks the tree in key order now,
  depth first, and our INDEX ON lays pages out as dBASE's does.
- **A blank date sorted first; dBASE's key for it is 1.0E+100**, after
  every date.
- **Equal keys stay in the order they came** (the entry above took them
  to be in record order): a record REPLACEd into a key goes after those
  there, whatever their numbers.  An insert goes past every key equal to
  it, down the tree and in its leaf.
- A leaf splits with the larger half on the left, an internal page with
  it on the right (32 keys: 15, one up, 16), and an internal page holds
  as many keys as a leaf (one more than ours), its last child's pointer
  after them.
- A removal borrows from no page and merges none; a page left empty goes
  out of its parent, and its number is never used again (the file keeps
  no free list, and we kept one in memory).  An internal key is kept the
  last key under its child: when that entry goes, the key becomes the
  new last, up the tree through rightmost children.
- APPEND BLANK puts a blank key in each index before the REPLACE, which
  is why dBASE's first leaf seemed to split by a rule of its own.
- The key expression is written with a space after it, then the NUL.
- On an empty table an expression's key length is that of a blank
  record (C + DTOC(D): C's width and 8); ours guessed 10 for anything
  but fields joined by +.

Held to dBASE III PLUS: four indexes (character, numeric, date, a
compound) under 72 random programs -- tables of 0 to 700 records, keys
of 2 to 30 bytes (12 to 42 to a page), up to 600 appends and key changes,
few distinct keys or many, blank dates -- every index byte for byte the
same but for what dBASE leaves as it finds it: the header past the
expression, the high half of a page's count, a key's padding to its
item, an internal page's last item past its pointer, a page past its
items, and pages out of the tree.  Test: xbase test_dbase3_ndx
(tests/dbase3: dBASE's own indexes, those bytes made 0, compared with
ours; its INDEX ON tree, read; the build before fails all five and walks
dBASE's file out of order).  xbc/tests/dupspan.prg checked record order
among equal keys after REPLACEs; it checks key order now.

### An error in a program was reported and passed over; dBASE III asks Cancel, Ignore, or Suspend — RESOLVED 2026-11-15 (user ruling)

The interpreter printed `*** message in FILE line N` and went on with
the next statement, taken to be dBASE III's way (ruling of 2026-10-30:
compiled programs are Clipper's, the interpreter dBASE's).  dBASE III
PLUS itself, run under an emulated PC, shows the message, a `?` under
the line, the line, `Called from - C:NAME.prg` for each program it was
called from (the innermost first, procedures by their file), and asks
`Cancel, Ignore, or Suspend? (C, I, or S)`: one key, either case, the
word shown after the question; Enter is Cancel; another key is no
answer.  Cancel says `Do cancelled` and releases the program's
variables, Ignore goes on with the next statement, Suspend says `Do
suspended` and RESUME goes on after the failing one.  The CANCEL and
SUSPEND commands say the same words (they said `*** Cancelled` and
`Suspended.`).  Told this, the user ruled the split stands: the
interpreter asks as dBASE does, compiled programs stop as Clipper's.

Now so.  Where the `?` goes is dBASE's parser's own; ours stands two
past an unknown name the line has (y = nosuch + 1: under the +, as
dBASE puts it), else in the second column.  Our messages keep their own
words ("Variable not found: nosuch", where dBASE says "Variable not
found.").  At the dot prompt dBASE asks "Do you want some help? (Y/N)",
which opens its help text; that we have not, and an error there is
still reported with `***`.  A Cancel in a function the prompt's command
called is carried out when the command ends.

Two faults the question found.  SET ESCAPE's look for Esc before each
program line keeps any other key typed ahead, and a line read at the
prompt (or by ACCEPT, INPUT, CREATE) took stdin alone: a program's run
cost the next command its first characters.  read_line takes what was
typed ahead first now.  And a compiled program that had filled the
variable table could not run its default error handler (the handler's
parameter wants a slot): it printed the interpreter's `***` and went
on.  Four slots past the limit open while a handler runs, and it
reports and quits as Clipper's does.  Tests: test_error_ask (each
answer, nested calls, typed-ahead text whole; the build before fails
it); test_edge_varstore, test_index_keyerr, test_stress_index and
test_udf_overflow answer Ignore; the xbc oracle lines up the new report
with a compiled program's (73 agree).

### A variable a procedure made outlived it — RESOLVED 2026-11-15

dBASE III and Clipper release, when a program or procedure returns, the
variables it made without declaring them: x = 1 in a procedure makes a
private variable of it.  Both engines kept every such variable (only a
PRIVATE declaration was undone on return), so a program's work was
still there at the dot prompt and a procedure's scratch variables in its
caller.  dBASE III PLUS, run beside it: `w = 3` in a procedure, then
TYPE("w") in its caller, is "U"; a program's x at the dot prompt is
"Variable not found."; a cancelled program's variables are gone.

A variable now records when it was made (a serial) and whether PUBLIC
made it.  A frame's return releases what was made at its depth, PUBLICs
and LOCALs aside, before the PRIVATEs' earlier values come back (at the
caller's depth: they had been made again at the callee's); a run from
the prompt releases at its end what it made at the top level, unless it
is suspended; CANCEL does both for every level.  The compiled program's
return (clip_leave) does the same.  A variable the callee finds already
made is the caller's and keeps what it is given, as before.  Tests:
xbc/tests/mvscope.prg (both engines; the oracle holds them together);
test_do_prg, test_procedure and test_phase5 read a program's variable at
the prompt after it ended, and now see none.  The user's ledger reports
and Teacher's Pet are unchanged.

### The lab's Quicksilver programs: macros in commands, SUM lists, a zero divisor, ten-character names — RESOLVED 2026-11-15

Five programs from the hospital laboratory's discs, Quicksilver-built
(the correlation study CORRPT, donor labels GR/ADDLAB, the analyser
capture loader LDAS, and ND), run beside their own executables under an
emulated PC, and beside dBASE III PLUS where the two part.  Synthetic
data stood in for the donor table and the capture file; the correlation
tables hold specimen QC, compared by checksum.  CORRPT now prints what
its Quicksilver build prints, byte for byte, in both engines, and leaves
its tables the same; GR's labels match; LDAS reads its file as dBASE
does.  What it took:

- **A command with a macro lost the rest of its line, and could
  overwrite memory.**  A token read out of a macro's expansion has its
  token_start in the expansion, so the text a command measured from it
  -- REPLACE &fld WITH e (the field, then nothing: "Expected expression
  after WITH", or a silent 0), FOR &c and WHILE &c (TO n lost), SUM,
  AVERAGE and STORE of &e -- was cut off at the expansion's end.  INDEX
  ON &k TO f measured from the expansion to the line's TO: a negative
  length, and memcpy wrote past the key (the DBT faulted; memcheck named
  the read).  They measure in the line itself now (lex_src: the & of
  the macro); INDEX ON writes the expanded key in the header, as dBASE.
- **SUM and AVERAGE took one expression.**  dBASE III's take a list
  (none: every numeric field) TO a list; `SUM a, b TO x, y FOR c` summed
  a, ignored b and y and the FOR.  A total keeps its expression's
  decimals; an average does too in the interpreter, as dBASE's (an N(5)
  field averaging 25.5 shows 26), and has SET DECIMALS compiled, as
  Clipper's.
- **A zero divisor stopped the interpreter.**  dBASE III gives no error:
  an overflow, shown as asterisks, false to every comparison (= and <>
  too), still one after more arithmetic; a field given it is filled
  with asterisks.  The interpreter does that now (a NaN); a program's
  error handler still sees the error, and a compiled program raises it
  as Clipper's.  MOD(x, 0) is x (it was an error).
- **A name past ten characters was not its field's.**  COR_PER's field
  is P_URIC_ACI; the program says p_URIC_ACID.  dBASE and Clipper keep
  ten characters; field lookup kept them all.
- **CLOSE ALL released the variables** (CORRPT's date was gone for its
  second report).  It closes files; CLEAR ALL releases.
- **APPEND FROM ... DELIMITED read a CSV**: a doubled quote kept, leading
  blanks kept, a last line without a line end read.  dBASE III PLUS
  ends a quoted field at its next quote, drops the blanks, and does not
  read that line; the interpreter reads it so now (Quicksilver itself
  differs from dBASE on two of the three).  A compiled program reads as
  before.

Left as they are: PACK shortens the file, where dBASE leaves the old
records' bytes past the end; the widths dBASE gives computed numbers
(24/4 shows "  6.00", a product wider) are not ours; TALK's SUM and
AVERAGE layout, and NDX() without the drive.  Tests: xbc/tests/macrocmd.prg
(both engines), test_div_overflow and test_append_dbase3 (the build
before fails both); ONERR2 and test_phase5 catch a type mismatch where
they caught a zero divisor.

### The interpreter showed numbers, listings and TALK as Clipper does — RESOLVED 2026-11-15

dBASE III gives every number a width and shows it at that width; the
interpreter used Clipper's automatic ten columns for nearly everything.
Measured against dBASE III PLUS (268 expressions, every pair of seven
field shapes under + * /), the rules, integer width n and decimals d:

- a literal as wide as it is written (5 is one, 1. two); a field its own;
- + and -: the wider n and one, the more d; *: n1 + n2 + 1, d1 + d2;
  /: max(n1 + d2, n2 + d1) + 1, d the most of SET DECIMALS, d1 and d2;
  a sign one column more;
- an assignment's variable ten wide when its value fits in ten, else the
  expression's whole width (x = x + 1 stays ten); a GET's variable its
  picture's width; a function's result as a variable would hold it;
- INT() the argument's whole width and no decimals; ROUND() one wider,
  the argument's decimals, a half up (ROUND(-2.5, 0) is -2) and a
  negative count to tens; MOD() as +, its remainder the divisor's sign
  (MOD(-123, 7) is 3: it was -4, in both dialects); MAX/MIN the wider and
  the more decimals; SQRT/LOG the argument's width, VAL the string's,
  both SET DECIMALS; STR(n) ten and no decimals; DOW() two;
- a number shown as zero without its sign (-1/300 is 0.00).

LIST and DISPLAY are dBASE's: a heading (SET HEADING is on by default in
the interpreter) of the expressions as typed, Record# unless OFF, each
column as wide as its value or its heading, numbers right, the last
column unpadded, a blank line after; DISPLAY with no list is the same
row, not a column of fields, and past the end shows the heading alone.
An expression list was taken as fields (LIST A * F listed A), a leading
OFF dropped the list, and a logical showed as T.  LIST STRUCTURE is
dBASE's layout, its last update today once the table has been written.
TRANSFORM(n, "") is ten wide with SET DECIMALS.

TALK speaks dBASE's lines, through the console stream (they never
reached the alternate file): "      1 record replaced", "Record No.",
"Record =", the count of COUNT, SUM's and AVERAGE's table, the value of
an assignment, "No find.", INDEX's and SORT's percentages, "No records
deleted" -- and nothing for USE, APPEND BLANK, SET FILTER and the rest
dBASE says nothing for.  DELETE and RECALL past the end are no error.
SORT takes ON before TO.  A compiled program keeps Clipper's display;
XBASE_WIDTHS=clipper gives the interpreter it too, which the xbc oracle
uses (the xbc compiler declares Clipper's rules itself: its parser had
sized literals by dBASE's).  The ledger reports compiled are unchanged;
interpreted, three totals of -0.00 show 0.00.  Test: test_dbase3_display
(tests/dbase3/WIDTHS.TXT is dBASE III PLUS's own output for WIDTHS.PRG;
the build before fails it); 94 expected outputs follow the new display.

Not done: the drive (C:) dBASE puts before file names.

### dupspan.prg took the builder half an hour to compile — RESOLVED 2026-11-16

xbc/tests/dupspan.prg (526c10de) was 4,600 straight lines; stage08 cc
took 374 s on it here and about 30 minutes on the builder, nearly all of
the slow32:xbase gate.  The same records and changes are loops over a
string of keys now (one letter a record), and compile in 0.6 s; the
output is unchanged, and the build before the fix it tests still fails
it.  The compiler's side is selfhost ISSUES-120.

### A parameter kept its argument's width — RESOLVED 2026-11-15

dBASE III sizes a parameter as a variable given the same value: DO P
WITH 21, 1.5, 12345678901 shows n as ten columns, 1.5 as ten and a
decimal, the eleven digits as eleven; a field passed (WITH F, N 6.2) is a
variable's width too.  The interpreter kept the argument's own width (21
two columns).  PARAMETERS, FUNCTION f(a, b) and a code block's
parameters take a variable's width now (val_as_variable, the one rule an
assignment, a parameter and a function's result share), except a GET's
set-block, whose value is the GET's own width.  Measured on dBASE III
PLUS (tests/dbase3/WPARM.PRG, in test_dbase3_display; the build before
fails it); test_do_with, test_set_proc and test_get_var follow it.

The builder's round caught the code-block case: xbc/tests/smoke.sh, a
Clipper program whose interpreter leg is held to Clipper's output, ran
with dBASE's display; it runs with XBASE_WIDTHS=clipper now, as the
oracle does.

### SET SAFETY asked nothing — RESOLVED 2026-11-15

dBASE III starts with SAFETY ON and asks before a command writes over a
file -- CREATE, COPY TO (and STRUCTURE, DELIMITED, SDF), SORT, TOTAL,
INDEX ON, SAVE TO, COPY FILE: "TC.ndx already exists, overwrite it?
(Y/N)", the name as the command completed it (COPY FILE's as typed) --
and before ZAP ("Zap T.dbf? (Y/N)").  The interpreter asks now, word for
word as dBASE III PLUS does (each command measured, answered both ways).
Yes goes on.  No to ZAP leaves the table; No to an overwrite, in a
program, is an error the question itself reports: the "Called from"
lines and Cancel, Ignore, or Suspend follow it directly.  No input (a
script that has run out) answers No.  SET ALTERNATE TO does not ask, in
dBASE either.  A compiled program and XBASE_WIDTHS=clipper never ask
(Clipper has no such questions); DBCREATE() never asks.  The ledger's
programs say SET SAFETY OFF beside SET TALK OFF now; their interpreted
reports are byte-identical to the build before.  Test: test_safety; four
tests that ZAP or write twice say SET SAFETY OFF.

Seen, not done: dBASE refuses to SORT a table of one record ("Not
enough records to sort."); xbase sorts it.

### SET ORDER TO took only a literal — RESOLVED 2026-11-15

`SET ORDER TO n` with n a variable, or any expression, left the order as
it was, silently, in both engines (the compiled program hands SET ORDER
to the interpreter's code).  It takes a numeric expression now, and TO
alone is natural order, as in dBASE III.  Found when a test walking
each order by `SET ORDER TO o` passed by walking the first four times.

### A record added or changed went into a FOR index whatever its condition said — RESOLVED 2026-11-15

INDEX ON ... FOR built the index right, but APPEND, REPLACE, GATHER and
BROWSE kept it up as if it had no condition: a blank record appended went
in, and a record changed out of the condition stayed.  A record's entry
is now its key only while the condition holds (compiled the first time,
for an index opened from its file): changing into it inserts, out of it
removes.


### Strings compared without regard to case — RESOLVED 2026-11-19

`"abc" = "ABC"`, `==`, `<`, `>`, ASCAN, ASORT, LOOKUP() and a report's
group breaks all folded a-z to A-Z before comparing, in both engines,
from the first commit of the interpreter (February).  dBASE III, FoxPro
2.6 and Clipper compare bytes: the Clipper guide's = ("the comparison is
based on the underlying ASCII code"), and dBASE III PLUS 1.1 and FoxPro
(foxrun case strcase) run, answer .F. .F. .F. .T. to "abc" against
"ABC" by =, ==, < and >, where xbase answered .T. .T. .F. .F.  Long texts and texts holding a NUL already compared by
memcmp, so the same comparison gave two answers by length.  The fold
also compared signed bytes, so anything past 127 sorted below "A".  All
of them compare bytes now.

SET EXACT ON was wrong beside it: "abc" = "abc  " was .F.  The guide
("must match exactly, except for trailing blanks"), dBASE III PLUS and
FoxPro all say .T., and < / >= treat the two as equal; == still counts
the blanks.  Both evaluators now go through one str_compare (util.c),
==, SET EXACT ON and SET EXACT OFF its three modes, by length, so a
long text compares as a short one does.  Found by the UTF-8 survey
(docs/plans/xbase-utf8.md).  The ledger's reports, compiled by xbc, are
byte-identical before and after.

It uncovered one dependence: CA's DATE.PRG tests
`SUBSTR(SET(_SET_DATEFORMAT), -4) == "YYYY"`, which had passed only by
the fold.  The guide's SET CENTURY says only that it "modifies the
current date format"; CA's own sample, which ships with Clipper to
"handle SET CENTURY", is the evidence that Clipper spells the format in
capitals once SET CENTURY has switched it: "mm/dd/yy", then
"MM/DD/YYYY", and a format set by name or by SET() is as given again.
Harbour does the same.
Probe fn-set-dateformat-century.

Seen, not done: SET(_SET_DATEFORMAT, x) takes only the twelve named
formats, and SET DATE FORMAT TO "yyyy.mm.dd" is not taken at all.  And
six Harbour comparisons differ before this change and after it:
cls-tbrowse-pan (getColumn: no such column), cmd-report-form and
ca-frmrun (a .FRM's expressions), cmd-list-printer, cmd-set-printer,
stmt-local-scope.

### A piped line's newline, read ahead by the Esc check, joined two lines -- RESOLVED 2026-11-19

With the term service on, the check for Esc while a program runs reads
the keys waiting, and keeps those that are not Esc for what comes next.
Piped input is keys too: the next lines were taken that way, and
read_line, taking them back, ended a line only on 13 (Enter) and dropped
10, so "DO CPU8TEXT" and "QUIT" were read as one command.  Old (the
same condition was there before UTF-8), and only timing showed it: a
program that ran long enough for the check to see the next lines.  A
newline from what was read ahead ends the line now.  No test: it hangs
on timing; seen when test_codepage_utf8 was run without --deny term.

### A value is 272 bytes, and compiled programs spend half their time copying them — OPEN 2026-11-21

Measured on the import driver of `~/majesty/run_xbase.sh` (an xbc-compiled
dBASE III program: APPEND FROM, then DO WHILE .NOT. EOF() loops of SEEK,
REPLACE and small helper functions), stage08-built, on a slow Westmere machine (KVM):
**29.7 billion instructions** -- 494 s on slow32-fast, 60 s on the DBT,
about 4 s on the M5 Max.  The whole run_xbase.sh is ~1m54s here.

PC sampled once a second under `slow32-fast -p 1` (495 samples):

| leaf | samples | share |
|---|---|---|
| `llvm.memcpy` | 228 | 46% |
| name lookup: `str_icmp`, `name_hash`, `memvar_norm`, `toupper`, `dbf_find_field`, `memvar_slot_ex`, `strcmp`, `memvar_find` | ~96 | 19% |
| function lookup by name: `func_call`, `builtin_lookup`, `func_name_hash` | ~18 | 4% |

**The memcpy is `value_t` itself** (expr.h): `char str[256]` inline in the
union makes every value ~272 bytes, so every copy of a number or a logical
moves 272 bytes.  The callers seen in the register dumps (every tenth
sample) are spread across everything that makes or moves a value --
`val_logic`, `val_str`, `val_num_dec`, `val_strn`, `memvar_find`,
`memvar_set`, `fn_len`, `fn_eof`, `eval_field_from_db`, `binop_core`,
`dbf_read_record` -- so it is the representation, not one hot spot.  xbc's
generated C makes it worse: `t0 = val_str(...)` returns by value, `av[0] =
t2` copies into argument arrays, `*val = store->vars[i].val` copies out of
the store, each a whole value.  A memvar slot is ~300 bytes for the same
reason.  The DBT's top block for the run is memvar_norm's loop (45M
executions) only because memcpy's time is spread over many blocks.

**The 46% is slow32-fast's, where memcpy is SLOW-32 code.**  The DBT
intercepts memcpy and llvm.memcpy.* with the host's (tools/dbt/dbt.c, the
memcpy_names table), so on the engine run_xbase.sh uses, a 272-byte copy is
one native call: the import is 60 s with the intercepts and 84 s with
`-I` (none), so interpreting the copies costs 24 s there, and the native
copies some unmeasured part of the 60.  Either way the fix is not a faster
memcpy but no memcpy: a value small enough that a copy is a few word moves
(as clang inlines a 16-byte struct copy; whether stage08 does is worth
checking), with strings immutable and shared by pointer.  The collector
(gc.h) already registers and frees the heap text of long strings
(GC_TEXT), conservatively from the segments and stack, so that is a
widening of what exists -- every string as GC_TEXT -- and needs no
reference counts: no increment and decrement on each copy, and nothing
for the conservative scan to disagree with.  What it does need is that
nothing writes into a value's text in place, which step 1 below finds.

The 256 looks like dBASE III's 254-byte character limit carried into the
type.  Long values already live in `ext` (val_text()/val_len() see them),
so there are two representations of a string today.

**The plan, slowly:**

1. Hide the field: the ~114 direct `.str` uses in xbase/src and
   xbc/runtime go through val_text() and its siblings, no change in
   behaviour, in small commits, each held to the gates.
2. Shrink it: once nothing reads `.str`, the inline buffer becomes a
   pointer (or a short inline buffer), and value_t 16-24 bytes.  The
   copies stay; they get ~15x cheaper.
3. Separately, the name lookups (19%): every variable reference in
   compiled code is `ast_eval_name(c, "name", ...)` by string, at run time
   -- the current table's fields scanned by name (field-first), then
   memvar_norm (upper-case copy through toupper), name_hash, a chain walk.
   Each reference site can keep what it resolved: a `static` per site, as
   clip_call's `clip_site_t` already does, keyed on a store generation
   bumped in slot_link/slot_free plus current_depth and
   memvar_locals_hidden (the only things that change what a name
   resolves to; nothing outside memvar.c writes a slot).  The upper-cased
   name and its hash once per site, not once per reference.

Gates: xbc/tests/run-stage08.sh (stage08 against clang), the xbase suite,
and the dBASE III / FoxPro oracles; these want clang, so the work is the
MacBook's.  The slow machine is the check: re-run run_xbase.sh there and
compare against the numbers above.

**Step 1 done (2026-11-21).**  Nothing outside expr.c names `.str`: the
107 reads in xbase/src went through val_text() (static inline in expr.h
now, so a read costs what the field did); xbc/runtime and xbc's generated
C had none.  val_text() returns `const char *`, and clang with
-Wcast-qual and the discarded-qualifier warnings finds no caller that
writes through it.  **What wrote into a value's text in place**, the list
step 2 needed, was four functions in clipfn.c, all rewritten to make a
new value:

- DESCEND and HARDCR copied the value and rewrote `v.str`.  For a value
  past 255 bytes that changed only the inline prefix, and the result kept
  the old text in ext: HARDCR on a long memo left its soft returns, and
  DESCEND of a long string was the string.  Had they reached ext, they
  would have written into text the argument shared.
- MEMOLINE and MEMOTRAN used a value's `str` as their scratch buffer;
  MEMOTRAN's result was cut at 255 bytes, so a long memo lost its end.
  It now sizes its buffer by its input (a pair becomes one byte, so never
  longer).

test_longval_text (LONGTXT.PRG) holds all three to a 308-byte value; the
build before failed each.  The only writer of a value's text left is the
constructor, val_strn().

**Left for step 2**, fixed 255-byte limits that are not `.str` but follow
from it: the `-` operator's trim-concatenation (ast.c) builds in a
256-byte buffer; MEMOLINE's line is 255 bytes at most; and many callers
copy a value's text into a 256-byte local (str_copy, snprintf) before
using it.  Each is a cut at 255 today and stays one until it is looked at.

**Step 2 done (2026-11-21).**  value_t is 16 bytes (type, ndec, nwidth,
and an 8-byte union whose VAL_CHAR member is `ext` and `len`); the inline
256 bytes are gone and every string is one representation.  val_strn()
copies the text to the heap and registers it as GC_TEXT; a copy of the
value shares the text.  The empty string and the 256 one-byte strings
come from a static table, not the heap (SUBSTR(s, i, 1) a character at a
time allocates nothing).  val_text() of anything not a string is "".

Found on the way:

- **A string literal past 255 bytes** was cut by the lexer (token_t's
  256-byte text), and the rest of it read as more tokens; s32-xbc wrote
  literals from the inline text, 255 again.  Fixed (a36f4535), compiled
  programs' test xbc/tests/longlit; the interpreter's source lines still
  end at 255 bytes (MAX_LINE_LEN), near dBASE III's 254.
- **The collector's explicit roots were a fixed 64**: the 65th call deep
  went unlisted and its arguments could be freed under it.  They grow
  now (1f3271e9).
- **A pin was a flag**: a tree's literal stayed for good after the tree
  was freed, which with every literal on the heap is a leak per macro
  line.  It is a count, ast_clone pins and ast_free unpins; 300,000
  passes of `x = &m` hold 0 KB.
- **The collector could not survive every string being registered.**
  majesty's reports, interpreted, stopped dead in the sixth report: a
  4 MB cycle of ten-byte strings was 384,000 registrations, a table of a
  million slots (16 MB), and the sweep calloc'd a second table that size
  in a fragmented 64 MB heap.  When that failed the sweep returned with
  the count unreset, so every statement after did a full mark and failed
  again -- no error, no output, 1,000 times the instructions a pass.  And
  a table that could not grow went on filling until a probe found no
  empty slot.  Now the sweep deletes in place (Knuth's Algorithm R, no
  memory needed), a registration is charged its allocator header and
  table slot (GC_OVERHEAD), a table that cannot grow is never filled
  past 90% (the block is then not collected, never a hang), and the scan
  reads each word with a load, not a call to memcpy.
- **A compiled program's main body was outside the scan.**  clip_init
  set the collector's stack base at its own frame ("main holds no
  values"), but the program's statements are the generated main(), and
  their temporaries sit in main's frame above it.  `? "char:", walk(1)`
  had "char:" freed while walk() ran statements, and printed whatever
  took its place.  Long strings and arrays were exposed before; with
  every string on the heap, xbc/tests/ndxkeep under stress showed it.
  The scan now runs to the stack's top.
- **XBASE_GC_STRESS=1** collects at every statement boundary: a value
  held where the collector does not look is freed at once.  The xbase
  suite, xbc's tests and the oracle pass under it; it found the item
  above, which every gate without it passed.

majesty, M5 Max on the DBT: 12 of 12 reports identical
to the build before, interpreted and compiled; compiled 4.7 s (4.6
before), interpreted 17.35 s (17.0).  On the DBT, which copies natively,
the 272-byte copies were cheap and short strings now cost an allocation,
so it is even there; the gain is a value a sixteenth the size, and
slow32-fast, where memcpy was 46% of the samples above.  On the slow
Westmere machine, everything stage08-built: the import driver 29.7 G ->
17.4 G instructions (-41%), 494 s -> 326 s on slow32-fast; 60 s -> 62 s
on the DBT (noise); run_xbase.sh 12 of 12 identical on both paths.  The
255-byte limits listed above are unchanged.

### A zero showed as -0.00 in compiled programs, and in TRANSFORM everywhere — RESOLVED 2026-11-21

A sum that should net to zero lands a hair below it in a double (0.3 -
0.1 - 0.2 is about -2.8E-17), and STR(n, w, 2) printed it as -0.00 in a
compiled program and 0.00 interpreted: the ledger's running balances,
compiled and interpreted, differed on four lines of three reports.  Seen
by the slow machine's run (stage08-built xbc); clang-built xbc does the
same, so the compiler was not in it.  val_unsign_zero (expr.c) drops the
sign of a number shown as zero, and it came in (b82f1a3d) as one of the
dBASE III display rules, which compiled programs do not follow; so STR
kept the sign compiled.  TRANSFORM with a picture never called it, so
TRANSFORM(-0.004, "99.99") was -0.00 on both paths.

dBASE III PLUS (run under dos-monster) shows STR(-0.001, 10, 2) and
TRANSFORM(-0.004, "99.99") as 0.00, and so does FoxPro 2.6 for the first
and for the near-zero sum (FoxPro keeps the sign in TRANSFORM(-0.004,
"99.99"), where dBASE does not; it also says the sum is not below zero,
which dBASE's own arithmetic makes exactly zero).  The Clipper guides say
nothing, and no Clipper ran here; Harbour shows 0.00.  Ruling (the user,
2026-11-21): compiled programs drop the sign too.  A zero keeps @('s
parentheses: dBASE shows TRANSFORM(-0.004, "@( 99.99") as ( 0.00).

Test: test_negzero (NEGZERO.PRG; the build before fails its TRANSFORM
lines) and xbc/tests/negzero (compiled; the build before printed -0.00 on
four lines).  The ledger reports are byte-identical compiled and
interpreted now; the interpreted ones are unchanged.

**Open, found on the way: @('s layout.**  dBASE III PLUS puts the
parentheses around the whole picture, the field two wider: -0.5 with
"@( 99.99" is "( 0.50)", -12.5 is "(**.**)" and 0.5 is "  0.50 ".  Here
"(" takes the field's first place and ")" is added: "(0.50)", "(*.**)",
" 0.50".  What Clipper does is not known here (the guide says only that
negative numbers are put in parentheses).  Interpreted, dBASE's is the
answer; compiled, it wants a ruling.

### dBASE III PLUS would not open a table written since 2001 — RESOLVED 2026-12-17

The header's year of last update was year - 1900, 126 for 2026; dBASE
III PLUS 1.1 refuses a table whose year byte is past 100 ("Not a dBASE
database") and itself writes the last two digits, 26.  Every table the
interpreter or a compiled program wrote was one dBASE III would not
open, while the NDX fuzz, which has dBASE write its own tables, stayed
green.  The year is written as dBASE writes it; LUPDATE() already read
a year below 80 as 20xx.  The ledger's eight tables differ from before
in that byte alone.  Test: test_dbf_lupdate.  Compiled programs write two digits
too (the user's ruling, 2026-12-17), though Harbour, and probably
Clipper, write year - 1900: two digits is the value every reader takes.

### Talk: our own messages under Clipper's display, four of them under dBASE's — RESOLVED 2026-12-17

With SET TALK ON, a compiled program (and the interpreter under
XBASE_WIDTHS=clipper) printed messages neither dBASE III nor Clipper
prints: "Database PEOPLE.DBF opened with 0 record(s).", "Record 1
added.", "1 record(s) copied." and the rest.  Clipper has no SET TALK
(its guide gives a directive that makes the command nothing); a
compiled program now accepts it and says nothing.  Under the
interpreter, APPEND FROM a delimited file, SET ORDER, JOIN and UPDATE
had our words too; they have dBASE III PLUS's ("      3 records
joined", "Master index: PN.NDX", nothing for SET ORDER TO 0).  Tests:
xbc/tests/talk.prg, test_multi_index, test_unique,
test_total_join_update, test_tier2_compat.

### ACCEPT, INPUT and WAIT went on from the current line, and took only a literal prompt — RESOLVED 2026-12-17

dBASE III and Clipper both start a new line, then show the prompt, an
expression of any type (ACCEPT p TO x, ACCEPT "X" + "Y" TO x).  The
prompt was shown only when it was a quoted literal, without the new
line, and WAIT wrote a newline after the key.  INPUT's number is held
as an assignment holds it (ten wide under dBASE's display; it was the
width typed).  Tests: test_accept_newline, test_accept_input.

### A number from LOCAL :=, STATIC := or an array literal showed at its literal's width — RESOLVED 2026-12-17

Under dBASE's display, x = 4 is ten wide and LOCAL x := 4 was one: the
declaration's initializer, a STATIC's and the elements of {1, 2.5, -3}
were stored as the expression made them.  They are held as an
assignment holds them.  Test: test_init_width.

### DBCREATE kept the case of its file name — RESOLVED 2026-12-17

DBCREATE("people", ...) wrote people.DBF, where CREATE and USE name the
file PEOPLE.DBF; on a case-sensitive file system the USE that followed
found nothing.  The base name is upper-cased as CREATE's.  Test:
test_dbcreate_case.

### ! was an unrecognized command — RESOLVED 2026-12-17

! <command> is RUN's other spelling in dBASE III and in Clipper's
std.ch.  It runs nothing on SLOW-32, as RUN does.  Tests: test_bang_run,
xbc/tests/talk.prg.

### PCOUNT() of a compiled main program was 0; the interpreter's exit status was always 0 — RESOLVED 2026-12-17

A compiled program run with words after its name gave them to its main
program's PARAMETERS, and PCOUNT() said 0: the count came from a
procedure's frame, and the main program has none.  It is the number of
words now.  The interpreter ended with status 0 whatever ERRORLEVEL(n)
had set; it ends with ERRORLEVEL()'s, as a compiled program does.
Tests: xbc/tests/mainargs.prg (run with arguments by run-tests.sh), and
test_exit_status in tests/run-tests.sh.

### How source is written: five defects of the manual's chapter 3 — RESOLVED 2026-12-17

Each held against dBASE III PLUS 1.1:

- Text after an expression was passed over: ? 1 2 printed 1, x = 1 2
  set x to 1, STORE 3 4 TO y stored 3, DO WHILE x > 5 6 looped on
  x > 5 -- in both programs.  Each is dBASE III's error now
  ("Unrecognized phrase/keyword in command", "Syntax error").  IF still
  passes over what follows its condition, as dBASE III's does.  A test's
  own line had the defect ("... (".T." read back ...)" printed only its
  first string).
- 1E3 and 3e-1, which dBASE III reads, were the number 1 and an error
  or nothing after it.
- .Y. and .N. were errors; dBASE III takes them as .T. and .F.
- ENDI, ENDD, ENDC, OTHE and DO WHIL, four letters of the word as
  dBASE III and Clipper take them: the compiler found no close for the
  block, and DO WHIL ran a program named WHIL.  prog_normalize_line
  spells them out for both programs.
- // and /* */ were "Unrecognized command" in the interpreter, which
  meant to take them (its scans for continuation and blocks know //);
  compiled programs took them.  They are taken out as a program is read,
  except on * and NOTE lines and in strings.

Tests: test_source_forms (SRCFORM.PRG, JUNK.PRG), test_get_var.

### Values and variables: the manual's chapter 4 — RESOLVED 2026-12-17

Held against dBASE III PLUS 1.1 and the Clipper 5.2 guide:

- A PUBLIC hidden by a PRIVATE (or a parameter) came back on RETURN as
  a PRIVATE of the caller, and was released when the caller returned:
  the program's PUBLIC was gone (TYPE() "U").  Both programs.  What a
  variable is besides its value -- scope, PUBLIC, order, maker -- is
  kept with the value now (memvar_meta_t) and given back with it.
- PRIVATE ALL, PRIVATE ALL LIKE and PRIVATE ALL EXCEPT declared a
  variable named ALL; nothing was hidden, and a procedure's changes
  stayed with the caller.  Both programs.
- Numbers compared exactly under the interpreter, where dBASE III takes
  a difference past the 44th binary place of the larger as none: 0.1 +
  0.2 = 0.3 is true there (and 1 = 1.000000000000056, not ...058).  The
  same difference is what + and - give.  Compiled programs keep exact
  doubles.
- RESTORE dropped a number's decimals (12.345 * 2 was 24.69, 24.690 in
  dBASE III), and SAVE wrote a number's length as ten whatever its
  decimals (dBASE III: 14 for 12.345) and a date's as 1 (0).
- A macro reached a LOCAL: &m with m = "v" was the LOCAL v, and &m = x
  set it.  Clipper: "you cannot refer to local variables within macro
  variables and expressions" -- the PRIVATE or PUBLIC of the name, made
  by an assignment if there is none; the value assigned is read where
  it is written.  TYPE() and &(expr) had the rule already.
- CTOD() of a day or month past its range was the blank date; dBASE III
  carries it over (02/30/26 is 03/02/26), and the interpreter does now.
  CTOD("12/17") was 12/17/00 in both programs, the blank date in dBASE
  III, and " 1/ 2/ 3" the blank date (01/02/03).
- TYPE() of text that does not compile is UE, Clipper's; dBASE III has
  no UE, and the interpreter says U.
- DISPLAY MEMORY is laid out as dBASE III lays it out (scope, hidden
  variables, numbers to eight places, the program that made each, the
  bytes used), the line of bytes available excepted.
- A call could keep 64 (interpreter) or 32 (compiled) variables hidden;
  past that a hidden variable was lost.  It is an error now, and a
  compiled call keeps only the variables that exist (an absent one needs
  nothing back), so Clipper's FRM_LOAD, which declares 62, keeps few.

- CLEAR MEMORY and CLEAR ALL in a procedure released its own variables
  only, and RESTORE without ADDITIVE the same; dBASE III releases every
  PRIVATE and PUBLIC, the callers' too (and Clipper's CLEAR MEMORY says
  so).  LOCALs stay.
- A macro of no variable, or of one not a string, was taken out of a
  string: "a &nosuch b" printed "a  b"; dBASE III leaves it as written.
- PUBLIC clipper is .T. in a compiled program, as Clipper documents for
  programs that run under both; it was .F.

Tests: test_data_values (DATA4.PRG, PRIVALL.PRG, MACLOCAL.PRG);
xbc/tests privall, maclocal, pubclip; test_bignum's CTOD("02/31/86") is
03/03/86.

### Expressions: the manual's chapter 5 — RESOLVED 2026-12-17

Held against dBASE III PLUS 1.1:

- 2 ^ 3 ^ 2 was 8 in both programs: the parser took one power and
  dropped the rest of the line (chapter 3's check made it an error).
  Powers apply from the left, 64, as in dBASE III.
- SQRT() of a large number was wrong in both programs: thirty steps of
  Newton's method from x / 2 (SQRT(1E18) was 1027651114.08).  libm's
  sqrt(), which the old comment said SLOW-32 lacked.
- "" $ "abc" was .T. and AT("", "abc") 1, in both; dBASE III: .F., 0.
- STR(n, w, d) took an exact half to the even digit (STR(0.125, 5, 2)
  0.12); it rounds as ROUND() does now, a half up under the interpreter
  (dBASE III: 0.13, and STR(-2.5, 3) -2), away from zero compiled.
- The blank date under the interpreter is dBASE III's unknown day:
  beside a date every comparison is false, two blanks are equal under
  every one, blank plus days is blank, a difference with one 0, CDOW()
  and CMONTH() "Unknown".  It was day 0, as Clipper has it, which
  compiled programs keep.
- A power's width under the interpreter is dBASE III's: ten columns
  less the left operand's decimals and point, SET DECIMALS or the left's
  decimals.  A number wider than its width loses decimals one at a time,
  then is shown as .1524157E+17 in the width, digits cut (dBASE III).

Tests: test_expr_values (EXPR5.PRG, the same bytes as dBASE III
prints); xbc/tests numops.

### Control: the manual's chapter 6 — RESOLVED 2026-12-17

Held against dBASE III PLUS 1.1 (FOR and SCAN, which it has not, against
FoxPro 2.6 for Windows, and the guide's Clipper 5.2):

- A DO CASE inside another hung the interpreter: the inner ENDCASE closed
  both, and the outer's next CASE said "CASE without DO CASE." and did not
  move on.  DO CASE has a depth now, kept across calls, LOOP, EXIT and
  BREAK; a stray CASE is an error that steps on.
- A WHILE scope was from the top of the file (ALL), not the current
  record, unless a scope was given: COUNT WHILE counted, and REPLACE WHILE
  replaced, the records before the pointer.  WHILE was asked only of the
  records FOR took, so a walk ran on past the record WHILE stops at.  Both
  as dBASE III: REST, and WHILE asked of every record in view.
- NEXT n counted the records FOR took and left the pointer one past the
  last (COUNT NEXT 2 FOR .F. walked the whole file); it counts the records
  it comes to and stays on the last, SORT excepted (dBASE III leaves it
  one further on).
- NEXT and RECORD took only a number (LIST NEXT k listed k beside every
  record), and a scope after LIST's list was part of its last expression
  (LIST n NEXT 2 listed every record).
- COPY TO took FOR only straight after a scope and WHILE never (COPY TO x
  WHILE n < 4 FOR n > 2 copied every record); SORT took no WHILE.  COPY TO
  walks with the other commands now (three loops became one), and both
  take their clauses in any order.
- COPY TO and SORT dropped a deleted record's mark; LIST and DISPLAY did
  not show it.  dBASE III and the Clipper guide keep and show it (*).
- LOCATE that WHILE or NEXT ended went to the end of the file; it stays
  where the scope ended.  CONTINUE keeps LOCATE's WHILE under the
  interpreter (dBASE III), not compiled (Clipper's guide).
- A condition that is not logical -- IF 1, CASE "x", DO WHILE n, IIF(1,
  ...) -- was false (a number in IIF() true unless 0) without a word.  It
  is dBASE III's error 37 under the interpreter and BASE/1066 compiled;
  after it, as dBASE III goes on: past an ON ERROR routine the line has
  done nothing, on Ignore IF and DO CASE are left whole, and a DO WHILE's
  lines run once before its ENDDO is error 96.  An error in the condition
  itself goes the same way (it ran the IF's lines with the IF uncounted).
  A stray ENDDO, or one closing a FOR or SCAN, is error 96.
- Loops nested 16 deep in all, through calls, and BEGIN SEQUENCE 8, were
  the most the interpreter took; the ninth sequence's error went to the
  eighth as a BREAK, silently.  Both grow.  A BREAK leaves the IFs and DO
  CASEs it jumps out of (one stayed counted each time).
- FOR evaluated TO and STEP once; Clipper's guide: on every pass.  The
  counter is a variable as an assignment makes one (ten columns under the
  interpreter, as FoxPro shows it) and takes a step's decimals.  FOR
  filled its loop entry before a function in its expressions could run
  loops of its own in the same entry.
- SCAN that ran out of records left the pointer on the last; it is past
  the end, EOF() true (FoxPro).
- LIST and DISPLAY of an empty table were the error "No records": dBASE
  III shows an empty line, and Clipper nothing.

The interpreter takes Clipper's ELSEIF (dBASE III has none; it was an
unknown command, and on Ignore every branch ran).  Not done: ON ERROR
with a command other than DO (chapter 15).

Tests: test_control (CONTROL6.PRG, CTLPROC.PRG: the dBASE III parts print
its bytes); xbc/tests scopes, ifnum.

### Procedures and functions: the manual's chapter 7 — RESOLVED 2026-12-17

Held against dBASE III PLUS 1.1 and the guide's Clipper 5.2:

- The interpreter nested function calls 8 deep (fact(9) failed) and call
  frames 32; DO recursion compiled faulted at about 75 levels, and a code
  block calling itself faulted.  Calls nest 512 deep under the
  interpreter and as deep as a 4 MB stack lets them compiled; past
  either is "Call stack overflow", which ON ERROR or an error block
  handles (with a few frames of its own, so the handler can run).
  Frames, loop entries and sequence slots grow, and the collector scans
  them (gc_add_scanner): it sees static memory and the C stack, not the
  heap.
- Hidden PRIVATEs were 64 a procedure under the interpreter (more an
  error) and 32 compiled -- past 32 the caller's variables were lost
  without a word (70 PRIVATEs: "1 0 0 0" for dBASE III's "1 33 65 70").
  Both keep them on one stack that grows (prog_hide).  s32-xbc took 16
  names of a PRIVATE, LOCAL or PARAMETERS list and dropped the rest, and
  a LOCAL list with initializers past 16 left all but the first
  undeclared.
- LOCALs counted against the 256 variables dBASE III allows, so
  recursion with declared parameters stopped near 250 levels ("Too many
  memory variables"); they have room of their own.
- A DO of a missing file, or past the call limit, answered with Ignore,
  repeated the error forever; it steps on.  A call refused for depth
  made a BREAK in an error block into "BREAK without BEGIN SEQUENCE",
  and ran an ON ERROR routine twice; and when the block's BREAK had
  unwound the caller, the refusal restored it, so it ran on without its
  LOCALs and the RECOVER took that error ("Variable does not exist")
  in place of the overflow.
- RETURN TO MASTER was "Variable not found: TO", and the procedure ran
  on past it.
- Cancel, answered to an error in a function, still finished the
  statement that called it (`? "a", f()` printed "a NIL"), and when the
  error was making a declared parameter, ran the function's first line
  at the dot prompt ("IF not allowed in interactive mode") after telling
  the error once for each parameter left.
- More than 64 functions of a program named as built-ins: the rest ran
  the built-in.
- The interpreter's numbers: widths past 255 columns showed nothing
  (dBASE III's width is 40 at most), and a number was shown in more
  than 19 columns, with more than 16 decimals, where dBASE III uses E
  notation.  STR() too narrow dropped no decimals (STR(123.456, 5, 2)
  was asterisks; "123.5" in dBASE III and the Clipper guide), and under
  the interpreter takes E notation before asterisks.

Not done: a preprocessor for the interpreter (dBASE III has none).
dBASE III's "Wrong number of parameters" stays lenient, as Clipper is.

Tests: test_calls (CALLS7.PRG, CALLPROC.PRG: dBASE III's bytes up to its
20-DO limit), test_udf_overflow, test_udf_cancel; xbc/tests recurse.

### Tables: the manual's chapter 8 — RESOLVED 2026-12-17

Held against dBASE III PLUS 1.1 (its OUT.TXT, and the tables and memo
files it wrote) and the guide's Clipper 5.2:

- A number too wide for its field was stored as asterisks without a
  word, and read back as 0.  Under the interpreter it is dBASE III's
  "Numeric overflow (data was lost)" and the field reads as an overflow
  (`***`; STR() and arithmetic keep it one); compiled, DBFNTX/1021
  "Data width error", whose default stores the asterisks, read as 0.
  A number that fits without some decimals (123456.7 in N(8,2)) was
  asterisks too: dBASE III drops the decimals, and so does the
  interpreter; compiled it is the 1021, the guide's "could not be
  accurately represented".
- A value of the wrong type was converted and stored (REPLACE name
  WITH 5 stored "5"; FIELDPUT(2, "x") made a number 0).  It is "Data
  type mismatch" (dBASE III; nothing of that REPLACE stored) or
  DBFNTX/1020 "Data type error" (Clipper: REPLACE, FIELD-> assignment,
  FIELDPUT).
- Memos were cut at 255 characters when read: LEN, ?, LIST, COPY TO.
  Compiled LIST showed a memo field blank, and cut a row at 1,024 bytes.
  dBASE III's LIST and DISPLAY of a named memo show it in a SET
  MEMOWIDTH column, wrapped, line under line; ours showed its first 255
  characters on the row.  TYPE() of a memo was "C".
- Clipper's character fields past 255: written whole, read as 255 (the
  value, COPY TO, APPEND FROM, SORT, JOIN, LIST) -- and LIST copied the
  field's width out of 256-byte buffers.  DBCREATE() took the width
  through uint8_t (undefined past 255).
- A record past 4,000 bytes (DBCREATE()) was made, and its first APPEND
  overran the record buffer (memory fault); TOTAL copied records into a
  4,000-byte buffer and fields into 256 bytes.  Past 4,000 bytes or 128
  fields a table is not made (the create error); past 128 fields
  DBCREATE() had made one of the first 128, and CREATE FROM likewise.
- CREATE FROM read a structure file whose appended record and count
  were not yet on disk (its last field missing); a table opened again
  is written out first (area_sync_file).
- COPY STRUCTURE TO ... FIELDS made every field; COPY STRUCTURE
  EXTENDED said "5 field(s) copied" (dBASE III says nothing).
- GO past the last record, compiled, quit on "Bound error"; Clipper
  goes to LASTREC() + 1, EOF() and BOF() true.  Under the interpreter
  GO out of range stayed put after its error: dBASE III goes to the end,
  or to record 1 with BOF() true for a number below 1.  A record number
  alone is GO in dBASE III, and was "Unrecognized command".  SKIP at the
  end, SKIP -1 at the beginning are dBASE III's errors ("End of file
  encountered", "Beginning of file encountered"); they were silent.
- ZAP left BOF() false and RECNO() 0 (dBASE III: true, 1).
- A number that rounds to zero from below was written "-0.00" to a
  field; dBASE III writes "0.00", and so do both programs now (fields
  are written as numbers are shown, by val_fit_fixed).
- DBF() and DISPLAY STRUCTURE showed the file name upper-cased; dBASE
  III shows it as typed.  Compiled DBF() is the alias (the guide).
- Compiled programs had 10 work areas (SELECT 11: "Alias does not
  exist"); Clipper has 250.  Areas are made as they are first used.
  SELECT(cAlias) gave the current area, not the alias's (0 for none).
- In Clipper's widths the interpreter's bare DISPLAY had a layout
  neither dialect has; it shows record numbers, as compiled.

Not done: memos as strings stay lenient under the interpreter (dBASE
III refuses REPLACE of a memo, and memos in expressions); strings past
254 likewise.  VALTYPE() of a memo is still "C" (Clipper: "M").  The
messages' wording and layout are chapter 15's.

Tests: test_tables8 (TABLES8.PRG, dBASE III's values), test_memo8,
test_wide8; xbc/tests tables.

### Records: the manual's chapter 9 — RESOLVED 2026-12-17

Held against dBASE III PLUS 1.1 and the guide's Clipper 5.2:

- NEXT counted the records SET DELETED or the filter passes over (LIST
  NEXT 3 over a deleted record listed two; COUNT and SUM NEXT counted
  short), in LIST, the other walks and SCAN.  It counts the records in
  view.  The record NEXT, REST and RECORD begin at is taken as it
  stands, as dBASE III and Clipper's DBSKIP() walk take it: GO 2 onto a
  record the filter hides, then LIST NEXT 2, lists it and the next in
  view (it listed nothing).
- Under an index, LIST NEXT and REST began where the index last stood,
  not at the record GO left (GO 5, LIST NEXT 2 listed records 4 and 5).
- LIST OFF NEXT 1 name listed every field of every record: OFF before
  a scope ended the clauses before the list.
- dBASE III's LIST column is as wide as its expression as typed, the
  blank before a following clause counted (LIST name, age NEXT 2: age
  4 wide); SUM and AVERAGE with TALK the same, SUM three wider than the
  wider of value and text.  With no records they say "No records
  summed" and show zeros at the expressions' decimals; every command's
  count of none is "No records ..." (four said "0 records").

Not done: dBASE III refuses a table open in two work areas at once
("File is already open"); both programs allow it.

Tests: test_records9 (RECORDS9.PRG, dBASE III's bytes); xbc/tests
records.

### Indexes: the manual's chapter 10 — RESOLVED 2026-12-18

Held against dBASE III PLUS 1.1 (its .NDX files, normalized) and the
guide's Clipper 5.2:

- SEEK and FIND found a record SET DELETED or the filter hides (SEEK
  "Ada" under SET FILTER TO dept <> "SALES" found Ada, in SALES).  They
  pass over hidden records and find the next only when it has the key.
- INDEX ON and REINDEX left deleted records out of the index, so a
  record recalled later was in no index.  Every record is indexed.
- SORT ON a date field sorted the dates as MM/DD/YY text.
- An index dBASE III made on TRIM(name) ends its short keys with a NUL
  and leaves its buffer's bytes after it: SEEK "Cy" on it found
  nothing, and SET EXACT ON found the wrong record.  A key read from a
  file ends at a NUL, the rest blanks (tests/dbase3/TRIMK.*, dBASE's
  own file and output).
- FIND "Dot" sought the quotes; FIND 900 on a numeric index sought
  text.  The quotes come off; a numeric key takes the number.
- A character key's length was the longest key in the data, so a
  record added later was cut short (INDEX ON TRIM(name), then
  "Charlotte": SEEK "Charles" found her).  It is dBASE III's, from the
  expression's form (index.c key_static_width).  Where dBASE III makes
  a key 1 wide (STR() with no length; LEFT, RIGHT, SPACE with a length
  not constant) its index is useless, every key a blank, and here STR()
  is 10 and the others the string's width: a difference the manual
  names, as it names the NUL-ended keys (written here with blanks) and
  dBASE III's order for a key that another begins.
- A key past 100 characters was cut to 100 without a word: dBASE III's
  error 23, "Index is too big (100 char maximum)", and no file left.
- A record whose key a UNIQUE index has already raised "Uniqueness
  violation" (143) on APPEND or REPLACE.  dBASE III and Clipper leave
  it out of the index, with no error; APPEND put it in.
- Under the interpreter, GO to a record the index does not hold is
  dBASE III's error 20, "Record is not in index", and the end of the
  file.  Compiled, GO goes there (Clipper's); LIST, DISPLAY, SCAN and
  the other walks from such a record showed another record (DISPLAY
  after GO 3 showed record 1).  They show it, then go on from its key.
- LIST NEXT and REST at the end of the file set EOF() false, and under
  an index listed from wherever the index's cursor was.
- SEEK and FIND with no index printed "No index active." and went on:
  dBASE III's error 26, "Database is not indexed", Clipper's
  DBFNTX/1020 "Work area not indexed".  SEEK of the wrong type is dBASE
  III's "Data type mismatch"; SET ORDER TO past the indexes its 106,
  "Invalid index number".
- Compiled, SEEK paid SET EXACT mind; Clipper's does not (the guide's
  SEEK).  DBSEEK() ignored its soft-seek argument.  SEEK(), FoxPro's
  function, did not pass over hidden records, and now says no "No
  find." under TALK.
- ON ERROR took only DO <procedure>; any other command (ON ERROR ?
  MESSAGE()) turned it off.  dBASE III runs the command.

Open, for chapter 15: ERROR() is 15 for a type mismatch where dBASE III
gives 9, and 111 for an index that is not there where it gives 1 ("File
does not exist"); MESSAGE() lacks dBASE III's final period.

Not done: dBASE III refuses a logical key (error 90) and SORT on a
logical field; both programs take them, false first.

Added after, on the user's word: Clipper 5.2's ORD...() functions, as
its DBFNDX driver has them (an .NDX file a bag of one order, both named
for the file); ORDDESTROY() is the unsupported-operation error the
guide gives DBFNDX.  DBCREATEINDEX()'s unique argument .F. made a
unique index under SET UNIQUE ON; DBSEEK() with no index raised its
error twice (xbc/tests orders).

Tests: test_index10 (INDEX10.PRG, dBASE III's bytes), test_dbase3_trim_keys
(tests/dbase3/TRIMK.*); test_unique, test_stress_index, test_on_error,
test_index_keyerr, test_index_boundary and test_memo_unique_rollback
moved to dBASE III's behaviour; xbc/tests indexes.

### Between tables and files: the manual's chapter 11 — RESOLVED 2026-12-18

Held against dBASE III PLUS 1.1 (the tables and text files it writes)
and the guide's Clipper 5.2:

- APPEND FROM ... SDF did not put its records in the open indexes: the
  index lost them, and SEEK did not find them.
- A ^Z at the end of a text file (DOS's end-of-file mark, which dBASE
  III and Clipper write) became a blank record, in SDF and DELIMITED
  WITH BLANK.  Reading stops there.
- APPEND FROM ... DELIMITED read a date in SET DATE's form; COPY TO
  writes YYYYMMDD and both programs read that, so the dates came in
  blank.  A logical is its first character, as dBASE III reads it (.T.
  is not true there).
- APPEND FROM a table took the field's bytes, whatever the two types:
  AGE N3 into N2 became 3, a date into a character field YYYYMMDD.
  dBASE III's conversions now (VAL(), the number at the right, DTOC(),
  else blank); compiled, Clipper's DBFNTX/1020 for types that differ
  and 1021 for a number too wide.
- APPEND FROM passed over a scope, WHILE and FIELDS: APPEND FROM x
  NEXT 2 appended every record.  dBASE III refuses them ("Unrecognized
  phrase/keyword in command"); compiled, they are Clipper's, with FOR
  and WHILE asked of the source, deleted records kept deleted.  Under
  the interpreter FOR is asked of the new record, as dBASE III asks it,
  and deleted records come too (SET DELETED OFF).  TYPE DELIMITED was
  read as a table.
- UPDATE searched the whole target for each key, so a FROM file out of
  key order updated what dBASE III leaves alone.  It is the merge
  dBASE III and Clipper do; RANDOM seeks the target's index, and is
  error 26 without one.  The other area is left at its end, this one
  on the last record updated.
- RENAME onto a file there replaced it: dBASE III's error 7 "File
  already exists", nothing compiled (Clipper's RENAME).  ERASE of a
  file not there was an error in neither.  TYPE of a file not there
  printed a line (error 1); TYPE wrote with printf, past SET ALTERNATE,
  SET CONSOLE and the printer, took TO PRINT for part of the name, and
  showed the carriage returns.  USE of a file that is no table said
  "File not found": dBASE III's 15 "Not a dBASE database", Clipper's
  DBFNTX/1012.
- FOPEN()'s default was read and write, and mode 1 emptied the file;
  FWRITE() wrote through a handle opened to read.  FRENAME() onto a
  file there replaced it.  FERROR() kept 0 after a failed FCLOSE(),
  FERASE() and FRENAME(), and gave the host's errno numbers (13 for
  access denied) for DOS's.  Handles start at 5, as DOS's do.  FREAD()
  replaced the buffer by the bytes read; it fills it, as Clipper's.
- LIST of every field showed a blank number as 0 (dBASE III shows the
  field's bytes), and compiled LIST showed a logical field as "T.".
  A Y or y in a logical field is true, as both read it.
- COPY TO SDF wrote a logical's byte as stored; dBASE III writes T or F.

Not done: dBASE III and Clipper end the text files they write with a
^Z; these end with their last line.  A date in a text file that is not
YYYYMMDD comes in blank, where dBASE III makes a date of its digits.

Tests: test_files11 (FILES11.PRG makes the files, FILES11B.PRG is
dBASE III's, with its output); test_total_join_update moved to dBASE
III's UPDATE; xbc/tests files.

### The functions: the manual's chapter 12 — RESOLVED 2026-12-18

Held against dBASE III PLUS 1.1 (each function's answer, one to a line)
and the guide's Clipper 5.2, its examples' results run:

- TRANSFORM()'s @C put CR after a negative number, not a positive one,
  and @CX never gave DB.  Compiled, @X with no template kept the minus,
  @BX put the blanks after DB, and @Z with no template showed 0.
- Under the interpreter TRANSFORM() rounded to the template's
  decimals.  dBASE III rounds to SET DECIMALS (a half to even, the
  8087's) and then cuts: 1.99 in 99 is 1, 1.56 in 9.9 is 1.5.  @( put
  "(" over the field's first place, losing a digit ((**) for -500 in
  999): dBASE III's field goes between parentheses, or blanks, with a
  place kept for the sign; a $ fills every leading blank, and with no
  template @B, @C, @X and @( shape ten digits and SET DECIMALS.
- STRTRAN() passed over its start and count (STRTRAN(s, "x", "y", 2)
  replaced every one) and would not be called without the replacement.
- PADL() cut a long value from the left, PADC() from both sides: the
  guide's PAD() keeps its first characters.  A number or a date was an
  error; the guide pads both.
- MEMOLINE() kept a line's carriage return (a line one short of its
  width, a CR in it), gave blanks past the last line (the guide's ""),
  and with word wrap off went on wrapping: MLCOUNT(s, 20, 4, .F.)
  counted the wrapped lines, not the hard ones.
- ASORT() passed over its order block; ASCAN() compared text exactly
  under SET EXACT OFF, where the guide's compares as = does.
- SUBSTR() under the interpreter was Clipper's: a start of 0 gave the
  first characters (dBASE III: the null string), a negative length
  nothing (the rest), and a start outside the string no error (62).
  SPACE() of a negative number, CHR() past 255, SQRT() of a negative
  number (it gave 0), LOG() of zero or less and STR() with decimals
  past 15 or not fewer than its width are dBASE III's errors 60, 57,
  61, 58 and 63; STR() with a width of 0 is "", a negative width ten
  columns.  Compiled, LOG(0) was an
  error, Clipper's overflow.
- CTOD("00/00/00") was 11/30/1999; it is the blank date.
- TYPE() of a value that is not text gave the value's type: dBASE III's
  error 11, Clipper's BASE/1121.  An argument of the wrong type was
  error 14 to ERROR(); dBASE III's is 11.
- MAX() and MIN() refused dates compiled (the guide takes them);
  BETWEEN() refused text and dates (FoxPro's takes any type).
- MOD() under the interpreter took the wider argument's width and the
  more decimals; dBASE III's are the dividend's.  ASC() shows four
  columns, ROW(), COL(), INKEY(), READKEY() three, PROW() and PCOL()
  four, as dBASE III shows them.  FKMAX() and FKLABEL() are dBASE III's
  under the interpreter (9; F2 to F10).
- ORDER() gave a number (INDEXORD()'s); FoxPro's and dBASE IV's is the
  controlling index's name.  SECONDS() had no hundredths; CURDIR() kept
  its leading separator.

Open, for chapter 15: under ON ERROR dBASE III goes on with the
command, the failed call's value a substitute (SQRT(-1) leaves an
overflow), and runs no handler for an error straight after another;
an error here ends the command.

Not done: dBASE III held a string to 254 characters, STR() to 19
columns (the ledger asks STR(n, 20, 2)) and CHR(0) to no character; NDX() gives the index file's name as it is on the disk, in
capitals, where dBASE III gives the name as typed.

Tests: test_functions12 (FUNCS12.PRG, dBASE III's output); xbc/tests
functions12; nine expected files moved for ASC()'s, INKEY()'s and
READKEY()'s widths, TYPE() of a value, @( and ORDER(); CPU8MODE.PRG
asks SUBSTR(s, LEN(s) - 1) where it asked Clipper's SUBSTR(s, -2).

### Locks, drivers, COMMIT, UNLOCK, DIR — RESOLVED 2026-12-18

Chapter 12 found nine of Clipper 5.2's functions missing, and adding
them found commands of both dialects missing too:

- UNLOCK [ALL] (dBASE III PLUS and Clipper) and COMMIT (Clipper) were
  "Unrecognized command" in both programs, and DIR (both) as well;
  dBASE III's LOCK() was an unknown function.
- RLOCK(), FLOCK() and DBUNLOCK() did nothing, DBUNLOCKALL() was
  DBUNLOCK().  An area now keeps its locks, as the guide describes
  them for one user: RLOCK() (LOCK()) releases the others and locks
  the current record, FLOCK() releases them and locks the table,
  DBRLOCK(n) adds one, DBRUNLOCK() releases one or all, UNLOCK the
  area's, UNLOCK ALL every area's, and closing the table its own.
  DBRLOCKLIST() lists them.
- RDDLIST(), RDDNAME() and RDDSETDEFAULT(): DBFNDX, with SDF and DELIM
  as the transfer drivers.
- READUPDATED() and READFORMAT() set and return UPDATED() and the block
  a READ runs first, as CA's GETSYS.PRG has them; GETDOSETKEY(block,
  oGet) runs a SET KEY block as GETSYS.PRG does (the guide's syntax
  leaves out the block), and the standard reader now does the same:
  the Get's edit assigned before the block, its buffer taken again
  after, UPDATED() kept, a CLEAR GETS in the block ending the READ.
- DIR lists the tables (records, date of last update, size) or the
  names a skeleton matches, in order, FoxPro 2.6's layout under dBASE
  III's heading (dBASE III under dos-monster finds no files to list).
  The bytes left on the drive are not shown.

Open: SET FORMAT TO is accepted and does nothing; chapter 13's.  CALL
(of a LOADed binary module) is not, there being none to run.

Tests: test_locks_dir; xbc/tests functions12.

### The screen: the manual's chapter 13 — RESOLVED 2026-12-18

Held against dBASE III PLUS 1.1, its screen read before each key it
took under dos-monster, and against the guide's Clipper 5.2 with CA's
GETSYS.PRG and READKEY.PRG:

- `?` and `??` wrote through buffered output and `@` through the
  terminal, so a program using both printed out of order, and ROW()
  and COL() missed what `?` wrote.  On a terminal the console now
  writes through it: in order, the cursor kept, the screen scrolled at
  the bottom row.
- Under the interpreter `?` evaluated every expression before it
  started its line.  dBASE III starts the line, then evaluates and
  prints each expression in turn (`? COL(), COL()` is 0 and 3), having
  first found every name the line reads: `?? "c", nosuch` prints
  nothing.  Compiled it is Clipper's QOUT(), the arguments first.
- QUIT in a program went back to the dot prompt; it ends the
  interpreter.  On a terminal the interpreter clears the screen as it
  starts.
- `@ ... SAY` of a logical showed .T. (dBASE III's T), and text past
  255 characters was cut.  Compiled, text past the right edge is cut
  there, as Clipper's is.
- A logical GET showed .T. and took any letter; it is one column, T or
  F (Y or N under a Y picture), and takes those.  A picture's capitals
  (@!, a template's !) were applied to what was typed, not to the value
  shown ("ab" under !X shows "Ab").
- A number's GET showed the value bare: 12.5 under 999.99 as "12.5",
  -3 with no picture in two columns.  It shows through its picture, or
  ten columns wide; a field's number has its field's template, so a
  blank field shows its decimal point and nothing more.
- "." typed in a number went in as a character (7.25 became 725.00).
  It takes what was typed before it as the whole number and moves to
  the decimals: dBASE III's, and GETSYS's oGet:toDecPos().
- RANGE refused a value with "Range: 1 to 120" on the bottom row, and
  the next key, whatever it was, went on.  dBASE III shows "RANGE is 1
  to 120 (press SPACE)" on row 0 from column 39 and waits for the space
  bar; an invalid date, refused with no message, is "Invalid date.
  (press SPACE)".
- SET DELIMITERS ON drew nothing.  The delimiters (TO's, or colons)
  stand either side of each GET.
- READKEY() was 12, or 36 after Esc.  It is dBASE III's code for the
  key that ended the READ, 256 more when anything changed; under the
  interpreter Esc is 12 either way, as dBASE III gives it, and compiled
  it is CA's READKEY.PRG.
- A GET came back to with Up edited the value it had when `@ ... GET`
  ran, and lost what the READ had stored in it.  Each GET's value is
  read as the editor comes to it (Clipper's setFocus; dBASE III edits
  the variable as it is).
- Up from the first GET and Down from the last end dBASE III's READ,
  and Up and Down keep the cursor's place in the field.  Compiled, as
  GETSYS, the READ stays at its ends unless READEXIT() is on (Up from
  the first went on to the second; Down from the last ended it).
- An Esc typed ahead of a READ interrupted the program.  Between
  statements only an Esc that is the next key does, as dBASE III looks
  at the first key alone.  An Esc that was the last key read as F2.
- A READ with no GETs returned at once; dBASE III's waits for a key and
  takes it.
- SET FORMAT TO did nothing.  Under the interpreter it opens the .FMT
  file in the work area (CLOSE FORMAT, and closing the table, close
  it); READ clears the screen and reads the format a page at a time, a
  READ line ending a page, PgDn and PgUp between them.  Compiled, as
  Clipper's, the format is a procedure compiled in (the .FMT file, as
  a DO's program file is) which READ calls first, and the screen is not
  cleared.
- EDIT was a layout of its own.  It is dBASE III's: the record number
  on row 0, SET MENU's help box, each field's name and its GET, and a
  READ for each record; PgDn and PgUp, Up and Down at the ends, Ctrl-End
  and Esc (the record as it was) as dBASE III takes them, Ctrl-U
  deleting and recalling, and a format, when one is open, in place of
  the layout.  SET MENU was read and not kept.

Open, for the rest of chapter 13: BROWSE is a layout of its own, not
dBASE III's; APPEND and INSERT, full-screen, are not there.  (BROWSE
is dBASE III's since the entry below.)

Tests: tests/screen, run by run-tests.sh's run_screen (screen.py
renders the terminal's output; each screen is the one dBASE III leaves
for the same program and keys); xbc/tests scrsay, scrqout, scrread and
scrfmt; expected files moved for an error in `?` now on a line of its
own, a logical GET's T, a number GET through its picture or right in
its field, and the dot prompt QUIT no longer comes back to.

### The screen, continued: the manual's chapter 13 — RESOLVED 2026-12-18

The rest of chapter 13 held to dBASE III PLUS 1.1 under dos-monster,
screen by screen, and the Clipper parts to the 5.2 guide.

- BROWSE was a layout of its own.  It is dBASE III's: the fields'
  names on the first row (row 7 under SET MENU's box), padded with
  dashes to the column, a column as wide as its field or its name and
  as many as fit 80 columns; the records from the current one down to
  row 18; the status bar on row 22 and "View and edit fields." on row
  24.  Its keys are dBASE III's: Up and Down a record, the page moving
  a row at its edges; PgUp and PgDn the page's rows less one; Home and
  End a field, then a record; Enter and Right past a field's end the
  next field, then the next record; Ctrl-Left and Ctrl-Right the
  columns a field at a time; Ctrl-U deletes or recalls, Ins on the
  status bar, F1 the box; Ctrl-End ends, Esc ends with the record as it
  was.  FIELDS, LOCK, FREEZE and WIDTH are dBASE III's; NOFOLLOW,
  NOMENU and NOAPPEND are taken.  BROWSE of a table with no records
  returns at once, as dBASE III's does.  Its rows are blanked with
  spaces: a clear per row overflowed the terminal's pending clears,
  which became a whole-screen clear repainted from a 24-row copy, and
  row 24 was lost.
- A memo field in EDIT and BROWSE is a stop showing "memo", as dBASE
  III's is; it was passed over.
- In a READ, Left and Right stopped at a field's ends.  dBASE III's go
  on to the field before or after, and Left before the first field and
  Right past the last end the READ, READKEY() 0 and 1.  Compiled, as
  GETSYS, they stay in the field.
- WAIT on a terminal read a line.  It takes one key and shows it, the
  null string for Enter or a key that is not a character.  ACCEPT and
  INPUT did not show what was typed, nor take Backspace; INPUT took a
  blank answer, or one that did not evaluate, as an error of the
  program.  It asks again on the next line, saying why, as dBASE III
  does.  Keys typed ahead of them are read in the order they were
  typed.
- Esc in a running program wrote "*** Interrupted" and stopped.  It is
  dBASE III's "*** INTERRUPTED ***", the calls, and "Cancel, Ignore,
  or Suspend? (C, I, or S)"; Ignore goes on.  Esc in ACCEPT, INPUT and
  WAIT does the same.
- ON KEY and ON ESCAPE with a command were taken and did nothing.  ON
  ESCAPE's command runs for Esc in place of the interruption, ON KEY's
  between statements while a key is waiting, the key left for INKEY();
  alone, each is taken off.
- MENU TO took a prompt's first letter only without a terminal.  It
  chooses that prompt and ends the menu, as Clipper's does.
- MENU TO, ACTIVATE MENU and ACTIVATE POPUP waited for ever at the end
  of the input (a script, a pipe).  MENU TO takes the current prompt
  there, as line mode does; the other two end as for Esc.
- DISPBOX() with a frame string drew single lines unless the string
  began with a double corner.  It draws the string's characters, a
  ninth filling the box, as Clipper's does.
- SET KEY's procedure was called with no arguments, and under the
  interpreter ran after the READ was over, not when the key was
  pressed.  It is given PROCNAME(), PROCLINE() and READVAR(), as
  Clipper gives them, and runs in the READ.
- READVAR() gave the variable's name as it was written.  It is in
  capitals, as the Clipper guide has it; SETKEY()'s blocks get the
  same.

Open: dBASE III's BROWSE offers to add records ("Add new records?
(Y/N)") at Down on the last record, and has an options menu on
Ctrl-Home; APPEND and INSERT, full-screen, are not there.  SET STATUS
is taken and does nothing.  SET MENU's box shows its arrows as ^ v < >.
(All but the arrows, and SET STATUS's console, done in the entry
below.)

Tests: tests/screen's BRW* (made by MKBRW.PRG), GETLR, WAITACC,
INPUTRE, ACCESC, ONKEY and MENUKEY, each screen dBASE III's for the
same program and keys but for ONKEY and MENUKEY (dos-monster gives
dBASE a key only when it waits for one, so ON KEY cannot be probed,
and MENU TO is Clipper's); screen.py --in renders the output from its
last whole-screen clear.  scripts/manual.py checks a screen: an
example of class .screen runs with the terminal and its output is the
screen it leaves.

### APPEND, INSERT and BROWSE's new records — RESOLVED 2026-12-18

On the user's word, the rest of dBASE III's editing screens, held to
dBASE III PLUS 1.1 key by key.

- APPEND alone was refused ("Syntax: APPEND BLANK | APPEND FROM").  It
  is dBASE III's: EDIT's screen on a new record past the last, kept
  when changed or by Ctrl-End (READKEY() 270 even untouched), taken
  back by Esc or by leaving it untouched; Enter at an untouched one's
  start ends APPEND, READKEY() 16; past a kept record's last field
  another comes; Up or PgUp from an untouched one goes to the record
  before, from a changed one keeps it and stays; past the last record a
  new one comes again; APPEND ends on the last record.  A new record is
  added at once (APPEND BLANK, the indexes with it) and taken back --
  its keys, then the record -- when it is not kept, since a GET cannot
  store into the record past the end.
- INSERT was not a command at all, with or without BLANK.  INSERT BLANK
  [BEFORE] puts a blank record after the current one, or before it, the
  records after it moved up; with an index open it is APPEND BLANK, as
  in dBASE III.  INSERT [BEFORE] edits it as APPEND does one record, and
  takes it back, the records after it moved down again.
- BROWSE's Down, or Enter past the last field, on the last record asks
  "===> Add new records? (Y/N)" on row 23 (not with NOAPPEND, which was
  taken and ignored); Y is a new record's row, "Rec: EOF/n" and "Add
  new records." on row 24, kept and taken back as dBASE III does it.
  PgUp and PgDn on a changed new row keep it and make another; dBASE
  III keeps it and shows the next new row where it was -- a display
  this does not copy.
- Ctrl-Home in BROWSE did nothing.  It is dBASE III's options on row 0
  (Bottom, Top, Lock, Record No., Freeze, and the time), Lock, Record
  No. and Freeze asked in dBASE III's boxes.
- BROWSE's READKEY() was its last READ's.  It is 256 more when anything
  was changed in the BROWSE, as dBASE III gives it.
- SET STATUS was read and dropped.  ON, EDIT, APPEND and INSERT show
  the status bar on row 22 in place of row 0's record number, and leave
  the screen as it is with the command line's bar ("Command"); OFF as
  the programs start, as the CONFIG.DB the screens were held to has it.
  dBASE III's console keeps that bar up and scrolls ? above it; here it
  does not (open, if wanted).

Tests: tests/screen APPKEYS, APPBACK, APPPGUP, INSKEYS, INSESC,
INSBLANK, BRWADD, BRWADD2, BRWOPT, BRWOPT2, BRWOPT3 and STATAPP, each
screen dBASE III's for the same program and keys.

### Reports, labels and the printer: the manual's chapter 14 — RESOLVED 2026-12-18

Probed for chapter 14 against dBASE III PLUS 1.1 itself (its files and
its printer captured under dos-monster) and against the C52 guide and
CA's FRMRUN.PRG and LBLRUN.PRG.  Fourteen of these could give a correct
program wrong output.

- REPORT FORM under the interpreter printed a layout of its own.  It is
  dBASE III's now, held byte for byte (CRs and the Ctrl-Z aside) to
  thirty-odd reports dBASE wrote: "Page No." and the HEADING beside it
  in its own strip, split at `;` and wrapped; the date; the title split
  at `;` alone and centred; numeric headings to the right; the first
  line of a record or of the headings pushed along when a cell runs
  past its column, the later lines at the column; the group lines at
  the margin less one; a blank line before a group heading except at a
  page's top; subtotals printed for a group with no records; a page
  break when a subtotal block or a heading has fewer than three lines
  left, a record printed whenever a line is left; the dBASE wrap (to
  the last blank within the width and one); a form feed before the
  report unless NOEJECT, and at the end if the form says so (NOEJECT
  does not stop that one), CR FF to the printer.
- LABEL FORM under the interpreter likewise: a label's blank lines are
  taken out and the rest centred, floor(blanks/2) above; the labels of
  a band padded to the width and the gap; the margin only before a line
  with text; lines trimmed.
- Both commands, in both dialects, walked every record of the table in
  its physical order: no scope (a compiled REPORT ignored NEXT), no
  WHILE, no index order, no SET DELETED, no SET FILTER.  They walk as
  LIST does, scope ALL unless given.
- LABEL FORM's FOR took the rest of the line, so `FOR ... TO FILE x`
  printed to the screen; TO PRINT was read and ignored.  The command
  is parsed with the lexer and the clauses REPORT FORM takes.
- SAMPLE printed one label of X's (the margin twice on its first line)
  and then no labels.  It is dBASE III's: a band of asterisks and the
  lines between, then "Do you want more samples? (Y/N)" until N, then
  the labels; a compiled program's is LBLRUN's.
- STR() under the interpreter, a number too wide for its decimals:
  dBASE III rounds the shortened form half to even (STR(1234.5, 5, 1)
  is 1234, STR(3703.5, 5, 1) 3704; STR(1234.5, 4) is 1235).  It rounded
  half up.  A report's numbers go through it.
- HEADING took a string literal only; it is an expression, and a
  non-character value a type mismatch.
- TO FILE and TO PRINT reports and labels did not show on the screen;
  dBASE III and Clipper show them unless NOCONSOLE (Clipper's, taken by
  both now).  TO FILE did not add .txt.  The screen part went to the
  screen alone; it is console output now, to the alternate file and the
  printer when they are on, with dBASE's form feeds there (the screen
  shows none; dBASE shows the character, a difference documented).
- TEXT ... ENDTEXT wrote to the screen alone, in both dialects; it is
  console output, to the printer and the alternate file too.
- `@ ... SAY` on the printer, down a row from inside a line, wrote LF;
  dBASE III writes CR, then CR LF a row (the compiled runtime keeps LF,
  as before).
- LIST FILES read its pattern as a token and wrote a list of its own;
  LIST and DISPLAY FILES [LIKE skeleton] are DIR's.
- CREATE REPORT asked a column's decimals only when they were not 0 to
  ask whether to total it, so a whole-number column could not be
  totalled, and asked decimals of a character column.  Both are asked
  for a number alone, the contents evaluated against the open table.
- SET SAFETY ON did not ask before REPORT or LABEL TO FILE wrote over
  a file; it asks, as dBASE III does.

Left as they are, and documented: dBASE III's ♀ for a form feed on the
screen; the bare CR after a band of labels; a logical label line, an
error in dBASE III, printed as .T./.F.; MODIFY REPORT and MODIFY
LABEL.  scripts/manual.py makes an example's form from a {.file} block
of CREATE REPORT's or CREATE LABEL's answers, takes env= in xBase
examples (the stepped clock, for the report's date) and checks the
chapters named.

Tests: test_dbase3_reports (dBASE III's own output for eleven reports,
four sheets of labels and one through an index with a record deleted,
tests/dbase3/REPORTS.*), test_report_forms; xbc textalt.

### Errors: the manual's chapter 15 — RESOLVED 2026-12-18

Probed for chapter 15 against dBASE III PLUS 1.1 itself (ON ERROR,
ERROR() and MESSAGE() over some sixty errors, its default report, the
execution errors and their values) and against the C52 guide.  Six of
these could give a correct program a wrong answer.

- ERROR() was the interpreter's own code (15 for a type mismatch, 36
  for a syntax error) and MESSAGE() its own words, so a handler that
  tested `ERROR() = 1` took the wrong branch.  Both are dBASE III's
  now, in both dialects: the number is the message's place in dBASE's
  list, the words its own (a period at the end); the operators' errors
  are 107 when the left operand's type has no such operator and 9
  when it has; SELECT of an area past 10 is 17, of a name 13.  An
  error dBASE has no words for keeps ours, with a period.
- dBASE III's execution errors were the interpreter's ordinary errors,
  which stopped the program to ask: SQRT() and LOG() out of range,
  CHR() past 255, SPACE() negative or too large, SUBSTR() starting
  past the end, STR()'s decimals, REPLICATE() too large.  They are
  dBASE's now: "***Execution error on" the message, a value (no
  number, shown as asterisks of the width; CHR() modulo 256; 254
  blanks; ""), and the program goes on, ON ERROR's handler after the
  line.
- A `?` line whose second item was in error had written its new line
  and its first item; dBASE III writes nothing of a line in error.
  The line is held until it is through, and let out at once when
  anything else writes or the cursor is asked for.
- CONTINUE with no LOCATE printed "No LOCATE active." in both
  dialects.  It is dBASE III's error 42 under the interpreter and does
  nothing compiled, as Clipper's.
- RETRY in a compiled program's ON ERROR routine did what RETURN does.
  Compiled code cannot run the line again, and Clipper has no RETRY:
  the compiler refuses it, and the manual gives the error block's
  `.T.`.
- A compiled program's "no table" error was BASE/1020, "Workarea not
  in use"; Clipper's is DBCMD/2001, "Work area not in use".

And as dBASE III has them:

- The report: the message, the `?` one past the end of the line (at
  the start for an unknown verb), the line without its && comment;
  at the dot prompt the same without the question (not dBASE's offer
  of help).  The mark in the middle of a line, where dBASE puts it
  after the expression that failed, is at the end here.
- A command that needs a table with none open asks "No database is in
  USE. Enter file name:", ON ERROR or not; an empty answer passes over
  the command, a name is USEd and the command run on it.
- USE of a table open in another area is error 3, "File is already
  open."  STRESS_WA.prg opened one twice and records the refusal now.
- A string the line ends inside is error 35 (it was taken to the end
  of the line); fifty-seven commands' "Syntax:" lines are error 10,
  which ON ERROR sees, with the usage shown at the dot prompt alone.

The compiler refuses at compile time, with Clipper's numbers, a
statement its expression leaves text after (C2001), a word that is no
command (C2005) and an unterminated string (C2007); they reached the
run time before.  run-oracle.sh takes the no-table question as the
start of an error; JUNK and FILES11B are skipped there (refused; DOne
by FILES11).

Left as they are, and documented: logical values compare and .AND.
and .OR. stop early (dBASE III calls both errors); STR() past width
19 and strings past 254 characters; in the interpreter an error inside
BEGIN SEQUENCE goes to RECOVER with no error block.

Tests: test_dbase3_errors (dBASE III's own output, tests/dbase3/
ERRORS.*), test_stress_workarea, test_phase5, test_udf_cancel; xbc
onerror and the compile-error block of run-tests.sh.

### Settings: the manual's chapter 16 — RESOLVED 2026-12-18

Probed for chapter 16 against dBASE III PLUS 1.1 itself (every SET word
cut to four letters, bad values, the date formats, SET CARRY under
APPEND, INSERT and BROWSE, SET FIELDS against some forty commands) and
the C52 guide.  Seven of these could give a correct program a wrong
answer.

- A SET word cut to four letters (SET DELE ON, SET DECI TO 4, SET DATE
  BRIT) was "Unknown SET option." on the console and the setting stayed
  as it was.  Every word, and ON, OFF, TO and the date names, may be
  cut to four letters now, as in dBASE III.
- DELETE and RECALL with ALL, REST or FOR left the pointer on the last
  record; dBASE III leaves it at the end of the file (RECNO() 8, EOF()
  .T. on a table of 7), as REPLACE and COUNT do.
- SET MENUS, dBASE III's spelling, was refused, and the menu box stayed.
- LIST, REPLACE, COUNT, SUM, REPORT FORM, LABEL FORM and every other
  walk through the records left SET RELATION's table where it was:
  `LIST name, b->x` showed the first record's b->x on every line.  The
  walks follow the relation at each record, and where they end.
- BROWSE's "Add new records? (Y/N)" wrote nothing to the alternate
  file; dBASE III writes the answer, Yes or No.
- Clipper's SET EXACT (lFlag) -- a switch's logical expression -- was
  not taken.
- SET DATE USA (Clipper's, mm-dd-yy) was not there.

And these, which a correct program does not meet:

- A bad setting printed a line of our own and went on, or set a value
  dBASE III refuses: SET DECIMALS with no TO set 0, SET MEMOWIDTH TO 3
  was taken.  They are dBASE III's errors now, which ON ERROR sees: 10
  for an unknown setting or a missing ON/OFF, 46 for a value out of
  range (DECIMALS 0-15, MEMOWIDTH from 8, TYPEAHEAD to 32,000, EPOCH),
  36 for a date name, 104 for a function key outside 1-10, 45 for SET
  MESSAGE TO a number in dBASE (taken here as Clipper's row).
- SET RELATION by a character key into a table with no index was taken
  (a SET RELATION TO dept INTO staff then sent staff to its end at the
  next GO); it is error 26, as in dBASE III.
- An expression that failed at the first record of a walk (SUM nosuch
  TO s) had moved the pointer to the top; it stays where it was, as
  dBASE III, which finds the name before it moves.  LIST still writes
  its heading before such an error, and dBASE III does not.

Added on the user's word (2026-12-18): SET CARRY (APPEND and INSERT on
the screen start from the record before, kept as they came; BROWSE's
new rows too, taken back as they came; APPEND BLANK stays blank), SET
FIELDS TO / ON / OFF and CLEAR FIELDS (the interpreter's alone --
Clipper has none, so compiled they are error 10; hidden from
expressions, LIST, COPY, COPY STRUCTURE, TOTAL, APPEND FROM, REPLACE,
BROWSE and EDIT, seen by index keys, filters, relations, LOCATE and
SORT; DISPLAY STRUCTURE's >), SET FUNCTION n TO (F1-F10 type the text,
; is Enter), and SET DATE FORMAT [TO] "picture" with SET(_SET_DATEFORMAT)
taking any picture.  SET DEBUG, STEP, DOHISTORY, HISTORY and TITLE are
accepted and change nothing; CATALOG and VIEW stay error 10.

Open: the dot prompt reads a line as the terminal gives it, so SET
FUNCTION's keys (and the arrows) are not taken there, only where a
program reads keys.

Tests: test_dbase3_sets (dBASE III's own output, tests/dbase3/SETS.*),
test_set_fields, the screen tests FKEYS, CARRY, BRWCARRY and BRWFLD;
xbc sets.

### Limits: the manual's appendix A — RESOLVED 2026-12-18

Each limit of the two programs probed past its edge, against dBASE III
PLUS 1.1 itself (indexes, procedures, nesting, parameters, variables,
GETs, relations) and the C52 guide.  Thirteen of these could give a
correct program a wrong answer; each was a fixed table that dropped
what did not fit.

- The interpreter's IFs past 32 deep said "IF nesting too deep" and went
  on in the wrong branch.  1,024 now; past them dBASE III's error 43,
  and the IF is passed over.
- Indexes past 7 (interpreted) or 15 were not opened, without a word, and
  so not kept up to date.  dBASE III's error 28, "Too many indices.", or
  DBFNTX/1027 compiled, the first ones open.
- DO ... WITH past 32 arguments dropped the rest: the parameters were
  .F. or NIL.  128 now, Clipper's; past that "Too many arguments".
- A menu's PROMPTs past 20 (interpreted) were not offered.
- SPACE(), REPLICATE() and the PAD functions of a compiled program cut
  their strings at 65,535.
- SUM and AVERAGE with no list summed the first 32 numeric fields.
- KEYBOARD kept 256 keys; the buffer holds 4,096.
- A function's STATICs past 16 lost their values between calls (both
  programs).
- INIT and EXIT procedures past 64 were not run.
- SET RELATION's list kept its first relation, compiled, and
  DBSETRELATION() replaced the relations rather than adding one.  Up to
  8 now, with TO, ADDITIVE and INTO (expression); the interpreter keeps
  dBASE III's one (error 10 for a second).
- A related table's own relation was not followed: A into B into C moved
  B and left C (both programs).  The chain moves as in dBASE III.
- SET KEY and SETKEY() past 32 keys did nothing.
- A #command or #translate list marker kept 16 elements.

And these, which a correct program does not meet:

- A code block naming more than 16 of its function's LOCALs was
  "Variable not found"; 128 now, and past them an error that says so.
- DECLARE a[0] made no array, and a DECLARE too large did nothing; an
  empty array, and "Bound error: array dimension".
- SORT stopped at 128,000 records and a 255-byte key; it now sorts runs
  of four megabytes and merges them from the disk.
- The compiler stopped at 512 functions, 2,048 PUBLIC and PRIVATE
  variables were 256 compiled, 16 low-level files, 64 GETs, 32 nested
  structures compiled (256 now).
- A compiled program's BREAK out of a by-reference call left a GC root
  behind.
- The compiler cut a line past 2,047 characters and compiled the rest as
  a statement of its own, and cut a long continued one with a warning;
  it refuses both now.  An expression of some 500
  operators overflowed the compiler's stack (16 KB a level in gen_expr,
  1 MB in the preprocessor's bindings); a few hundred bytes now.
- USE past the last file gave DOS error 2, file not found; it is 4.

Tests: test_limits (xbase), limits (xbc).

### File names whose case differs — RESOLVED 2026-12-20

xbase lost files on a file system that tells cases apart, which Linux's
does and the Mac's usual one does not; the builder's round found it, and
it never showed on the Mac.  A program's names are DOS's, where case
never mattered, and xbase itself writes them in two cases: a table's
base name upper-cased (USE c1 is C1.DBF), a report's or alternate
file's as typed with `.txt` after it.  So on Linux:

- `FCREATE("d1.dat")` then `APPEND FROM d1.dat DELIMITED` looked for
  D1.DAT and said the file was not there;
- `REPORT FORM ... TO FILE REPOUT` wrote REPOUT.txt, and `TYPE
  REPOUT.TXT` found nothing;
- `RENAME note2.dat TO c1.dbf` went ahead over C1.DBF, where it must be
  refused.

existing_case() and ll_existing() had covered a few places with one
more spelling, upper case.  Now every open, remove, rename and stat in
xbase goes through util.c's xb_fopen, xb_remove, xb_rename and xb_stat:
the name as typed when that file is there, else the file in its
directory whose name differs only in ASCII case, else the name as typed
(a new file is made as it is named).  Programs compiled by xbc use the
same sources, so they are covered too.  tests/run-tests.sh: 219/219 on
Linux (it was 217) and on the Mac.  The script also prints a failing
test's diff now (it printed the first five lines of each side, which were
the same), and stops at once when python3, which the screen tests need,
is missing.
