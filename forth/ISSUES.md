# SLOW-32 Forth — Issues & Recommendations

This document tracks bugs, architectural limitations, and potential improvements identified during the code review of the Stage 4 Forth kernel.

## Critical Bugs & Standard Violations

### 1. `EVALUATE` Overwrites `TIB` (Resolved)
The `EVALUATE` primitive previously copied input strings into the `tib` buffer.

- **Status**: Fixed in `86b3f41`. Implemented `SOURCE` as a pointer/length pair (`var_source_ptr`, `var_source_len`). `EVALUATE` now saves the caller's source state on the return stack and restores it after interpretation.

### 2. `S"` in Interpretation Mode (Resolved)

- **Status**: Implemented in `kernel.s` (`squote_interpret`): when `STATE=0`,
  `S"` parses into alternating transient buffers (`squote_ibuf0` /
  `squote_ibuf1`) and pushes `( c-addr u )`. Covered by
  `tests/test-squote-interp.fth`.

### 3. Missing Dictionary Bounds Checks (Resolved)
Primitives that advanced `HERE` lacked overflow protection.

- **Status**: Fixed in `86b3f41`. Added checks against `user_dictionary_end` in `COMMA`, `ALLOT`, `C,`, and word definition headers. Overflow now triggers a system reset via `ABORT`.

### 4. `PAD` Buffer Conflict (Resolved)

- **Problem**: A single fixed `pad` BSS buffer was shared by `WORD`/`: `/`CREATE`
  (counted names), pictured numeric output (`<#`/`HOLD`/`#>`), and `.`
  conversion, while the `PAD` word returned `HERE 128 +`.
- **Status**: Split into dedicated buffers:
  - `word_buf` (256 B) — parse / define name buffer; length capped at 255
    for `WORD`, 127 for dictionary headers (IMMEDIATE uses length bit 7;
    31 since 2026-10-10, see "Closed the same day" below)
  - `pno_buf` (128 B) — pictured numeric output and `.`
  - `PAD` remains `HERE 128 +` (ANS transient region above the dictionary)
- Covered by `tests/test-pad-isolation.fth`.

### 5. Brittle Branch Offsets in `COLD_START` (Resolved)
The boot code used hardcoded numeric offsets for `0BRANCH` and `BRANCH`.

- **Status**: Fixed in `6e0b3ba`. Added label-difference support to the assembler and updated `kernel.s` to use computed offsets (e.g., `target - .Lhere`).

---

## Performance & Optimization Opportunities

### 6. Inefficient `MOVE` and `SEARCH` (Resolved)
These were implemented as byte-by-byte loops in `prelude.fth`.

- **Status**: `MOVE` is a kernel primitive calling `memmove()`. `SEARCH` is now
  a kernel primitive using host `memcmp()` over candidate windows (empty
  needle / not-found semantics preserved). Removed the Forth `(STREQ)` helper.

### 7. Native `MULHU` for `UM*` (Resolved)

- **Status**: `UM*` already uses `mulhu` (unsigned high multiply). `M*` continues
  to use signed `mulh`. No further change required.

### 8. `FIND` Efficiency (Resolved 2026-10-10)
The `FIND` word performs a linear search through a linked list of word headers.

- **Note**: While standard for Stage 4, as the dictionary grows (prelude + user code), lookups will slow down significantly.
- **Future**: Consider a hashed dictionary or a more efficient search structure for Stage 5. Not blocking; stage01 tools remain usable.  (Done 2026-10-10: the `dict_find` cache, see "Closed the same day" below.)

---

## Usability & Diagnostics

### 9. Vague Error Messages (Resolved)
When a word was not found, the interpreter printed only `?`.

- **Status**: Fixed in `ba29655`. The interpreter now prints the offending word name (e.g., `XYZZY ?`) before the newline.

### 10. Stack Size Limits (Resolved)

- **Status**: Data and return stacks are **8192 bytes (2048 cells)** each
  (was already 4 KB; raised further for deep recursion / nested `DO`).

---

## Hardening (this pass)

| Area | Change |
|------|--------|
| `HOLD` | Aborts if the pictured buffer underflows past `pno_buf` |
| `PICK` | Aborts if the index would read past `dstack_top` |
| `WORD` / `:` / `CREATE` | Length caps prevent writing past `word_buf` / 7-bit header length |
| Buffer split | Parse, pictured numbers, and user `PAD` no longer alias |

## Forth 2012 pass (2026-10-10)

The gforth-shipped Forth 2012 suite (`tests/run-forth2012.sh`) was run
against the kernel for the first time: 136 wrong results and 105 undefined
words in coretest alone at the start, 0 and 0 at the end across all eight
files (residue: gforth's `ROOT` wordlist, floating point).  README.md
"Forth 2012 conformance" lists the behaviour that changed.  Defects it
exposed, all resolved in this pass:

| Item | Defect |
|------|--------|
| 11 | Comparisons returned 1 for true; `SEARCH` too |
| 12 | `HERE` pushed the address of the pointer variable; `PAD` (`HERE 128 +`) overlapped `interp_saved_ip`, and `PAD 5 BLANK` took the interpreter down once the prelude had grown |
| 13 | `FIND` returned `0 0` on failure and `xt 1` for every hit |
| 14 | `WORD` ignored its delimiter, uppercased, and shared `(WORD)`'s buffer; tabs did not delimit; `>IN` was left on the delimiter |
| 15 | `NUMBER` accepted characters below `0` as negative digits, so `.(`'s own `( "text)" -- )` comment compiled |
| 16 | `'` `[']` `POSTPONE` left 0 for an undefined name; `IS` then wrote through address 8 |
| 17 | `:` was IMMEDIATE (a defining word could not contain `:`), and no smudge: a definition found itself, an aborted one stayed callable (the fault at PC 0xff0e8e90 seen all over) |
| 18 | `WHILE` left (dest orig): a second `WHILE` took the first's patch cell as the loop start |
| 19 | `IF`..`+LOOP` `DOES>` did nothing when STATE was 0, so `[ POSTPONE-X ]` compiled nothing and `pWEIRD:` lost its `DOES>` |
| 20 | `.` printed `/` for `HEX -1`; `UM/MOD` dropped the remainder's 33rd bit; `*/MOD` floored while `/` truncated |
| 21 | `FILL` with a zero count filled 4 GB (`0 DO`) |
| 22 | `CATCH` did not save the input source: an `EVALUATE` that threw left the interpreter reading the evaluated string |
| 23 | `REFILL` set neither `#TIB` nor `>IN`; no `[IF] [ELSE] [THEN]`; no double literals; no `ENVIRONMENT?` of use (an older one at the end of the prelude shadowed the new one for a while); no `DEFER!` `DEFER@` `DU<` `D2*` `D2/` `M*/` |
| 24 | `POSTPONE S"` and `ABORT"` under `[ ]` interpreted the string (STATE-smart `S"`): `(S")` added |

Found on the way, in selfhost: cc.fth's `STRUCT-SIZE` called `TYPE-SIZE`
and `ALIGN-UP` before they were defined.  The old interpreter printed
`TYPE-SIZE ?` and carried on compiling the rest of the line, so the two
calls were simply missing from the compiled word (selfhost ISSUES-85).

Closed the same day, in a second step:

- Compile-only is a header bit (bit 5 of the length byte, `COMPILE-ONLY`
  sets it), checked by the text interpreter on a direct interpretation, as
  the standard's is -- so `[ POSTPONE-+LOOP ]` runs while a bare `IF` at the
  prompt is `IF is compile-only` and `-14 THROW`.  The "no definition open"
  heuristic is gone.  The bit cost the name-length cap: 31 characters, the
  standard's minimum; nothing in the tree had a longer name, and a longer
  one is kept and looked up as its first 31.
- Item 8: `FIND` and `SEARCH-WORDLIST` share `dict_find`, a direct-mapped
  1024-entry cache {hash, wid, header, epoch} in front of the linked list
  (FNV-1a over the folded name).  Hits are verified by name; misses are
  cached with the epoch and every new header bumps it; `MARKER` clears the
  table (`DICT-CACHE-CLEAR`) because it moves DP back.  Loading cc.fth:
  112M -> 39M instructions.  Compiling stage02's cc-min-pass1.c with cc.fth:
  826M -> 753M, output byte-identical -- the compiler's own work dominates
  that run, so this is a load-time win mostly.

That gate stubbed `0E FDROP F@ FCONF=` for ttester.fs' no-FP-stack branch
until the manual pass below gave the kernel floating point.

## The manual pass (2026-12-19)

Writing the Forth manual, every word set the standard has is now here:
Core, Core extensions, Block, Double, Exception, Facility, File, Floating
point, Locals, Memory allocation, Programming tools, Search order, String
and Extended characters, each with its extensions.  Gerry Jackson's suite
(`tests/run-forth2012-suite.sh`, not vendored) totals 0 errors, its
floating-point files 0, and paranoia finds no failures, defects or flaws.
`tests/test-standard-fixes.fth` holds the defects that could give a
correct program a wrong answer: `S"` interpreted dropped a leading space;
`IMMEDIATE` was itself immediate; `+LOOP` missed the crossing for a step
near the largest; number prefixes refused a sign after them; `'c'` was
upper-cased; `RECURSE` in `:NONAME` and `CASE` past 64 `OF`s failed;
`ABORT"` and the file words gave non-standard codes; `SET-ORDER` with
more than eight word lists wrote past its table; `READ-LINE` dropped a
CR inside a line; `DUMP` lost its end address and underflowed the stack.
`SEE` was missing; it reads a definition back from its thread.

Found on the way: the bootstrap check (selfhost/stage01/run-selfhost-kernel.sh)
looked only at whether the linker wrote a file, and the kernel's calls to
`memcmp` and the tube had been linking to address 0 (`_start`) unseen.
`mmio_minimal.s` now has `memcmp` and a stand-in for each C function the
kernel calls -- no terminal, no heap, no tube, floating point that gives
NaN -- and the script fails on a link error.  The stage01 linker's
symbol tables grew to 2048 for the kernel's 590 symbols.

Decisions and what is still open:

- `-0E` is not negative to `REPRESENT`, `F.`, `FS.` and `FE.`: they write
  `0.`, where gforth writes `-0.`.  12.6.1.2143 asks whether r is
  negative, and -0 is not less than zero.  `F0<` agrees.
- `S\"` compiled copies into data space without a bound (interpreted it
  is the 256-character buffer, and -18 past it).
- `EKEY>CHAR` gives a character only below 128; a UTF-8 character comes
  from `EKEY>XCHAR`.
- `XKEY?` is `KEY?`: true when a byte waits, not a whole character.
- Division (found writing chapter 1): `FM/MOD` floored only when the
  symmetric quotient was already negative, so `-1 S>D 2 FM/MOD` gave
  quotient 0, remainder -1 (not -1 and 1) -- a wrong answer the suites
  never asked for.  And every dividing word gave the machine's answer
  for a zero divisor (`7 0 /` was -1) and for a quotient past a cell
  (`UM/MOD` returned nonsense); they are ambiguous conditions, and now
  `THROW` -10 and -11, the codes 9.3.5 gives them.  gforth 0.7.3 does
  the same in its mixed-precision words, but its `/` and `MOD` give
  what the host's divide gives.  forthc's compiled `/` still gives the
  machine's answer: it has no `CATCH` to report to.
- `ACCEPT` (found writing chapter 2) was the text interpreter's own
  line reader: besides filling the buffer it was given, it made what it
  read the input (`#TIB`, `>IN` 0), so the rest of the line that called
  it was lost and the next line read twice; and it returned -1 at the
  end of the input.  The reader is now `(ACCEPT)`, and `ACCEPT` is the
  standard's (6.1.0695), in the prelude.
- The exit status (the user's ruling, 2026-12-19): an error that reaches
  `QUIT` when the input is not a terminal makes the eventual status 1,
  though the kernel reads on as before; on a terminal it stays 0.
  `tests/run-tests.sh` checks it.
- Names past 31 characters (found writing chapter 3) were cut to 127
  and then read through a 5-bit length: two names alike in their first
  31 characters were one name, the later definition silently replacing
  the earlier, and a name of 32 to 63 characters was marked
  compile-only (64 and more, hidden too).  `:`, `CREATE` and the locals
  now refuse such a name (-19).
- A prefix, sign or `_` with no digit (`$`, `%`, `_`, `-$`) was the
  number 0; it is now no number.
- The text interpreter did not check the data stack.  It now says an
  underflow (-4) between words, as gforth does.  The first run found two
  stage01 archiver mistakes that had cancelled out: `OUT-WR` dropped a
  cell `WRITE-FILE` never gave, and `COPY-FILE-TO-MDATA` left the file
  size behind; and a kernel test giving `#>` one cell.
- `.S` (chapter 4) wrote the depth and then the stack top first; it now
  writes `<depth>` and the stack bottom first, gforth's form, which the
  standard leaves open.  It moved from the kernel to the prelude.
  `tests/arith-fuzz.py` holds every arithmetic word to Python's answers
  (some 85,000 cases on three engines when chapter 4 was written; none
  differed).
- Chapter 6 found three.  `DO` and `?DO` pushed no tag on the compiler's
  control-flow check, so `;` passed a `DO` left open, and a `THEN`
  inside a `DO` took the loop's address for its `IF`'s, compiling the
  wrong branch in silence; they now push a DO-SYS tag that `LOOP` and
  `+LOOP` require (-22 otherwise).  A deferred word given no action
  executed address 0 and stopped the kernel; it now starts as an error
  (-2, "deferred word not set").  And `MARKER` kept only `HERE` and the
  FORTH list's last word: words in other word lists, the search order
  and the compilation word list stayed as they were.  `WORDLIST` now
  chains the lists it makes (a second cell, `(WORDLISTS)`), and
  `MARKER` puts back each list's head, the order and the current list.
- Chapter 7 found two more of the kind: `CASE` and `OF` pushed no tag,
  so `;` passed a `CASE` left open and `ENDCASE` resolved an `OF` with
  no `ENDOF`; they now push CASE-SYS (4) and OF-SYS (5) through the
  prelude's `(CF-PUSH)` and `(CF-POP)`.  And `LEAVE` outside any loop
  compiled, leaving the kernel's leave list pointing into the dead
  definition for a later `LOOP` to patch; it now needs a DO-SYS below
  it (-22).  `tests/loop-fuzz.py` holds DO/?DO/+LOOP to 6.1.0140 (some
  15,000 loops on three engines; none differed).
- Chapter 8: `S\"`'s `\x` consumed two characters whatever they were,
  so `\x4"` took the closing quote for a digit and ran the string on
  into the rest of the line, and one digit was shifted as if a second
  followed (`\x4` was 64); it now takes up to two hex digits and only
  those, as gforth does.  And an error report under another `BASE`
  wrote its code and line number in that base; it is now decimal, and
  `BASE` is left as it was.
- Chapter 10: the interpreter, `'` and `POSTPONE` wrote an undefined
  or compile-only name themselves, and only when no `CATCH` was active;
  `.THROW` said nothing for -13 and -14.  So an undefined word caught
  and thrown again, or a program's own -13 THROW, was reported with no
  word at all.  The name is now kept (`(THROW-NAME)`) and `.THROW`
  writes it; -1, -2, -13 and -14 have their meanings in `THROW-TEXT`,
  and a bare -2 THROW no longer repeats an earlier `ABORT"`'s text.
- Chapter 11: an uncaught error reset the search order and the
  compilation word list to FORTH alone, which `QUIT` does not do and
  gforth does not; as the kernel reads on after an error, the lines
  after it found other words, or none (with one name in two lists, the
  other one in silence).  They now stay as they were.  `ORDER` writes
  FORTH, ASSEMBLER and EDITOR by name.  The lookup cache was held to
  every change of order and of word list (a name defined ahead of the
  one cached, a list added after a lookup): it follows them all.
- Chapter 12: a relative name given to `INCLUDED` or `REQUIRED` in a
  file being included was taken from the directory the program started
  in, so a library could include its own parts only when run from its
  own directory.  It is now looked for beside the including file
  first, then as before, as gforth looks.  The file words otherwise
  matched gforth throughout: long lines in pieces, CR LF, a last line
  with no end, positions past the end, resizing, closed and invalid
  fileids.  run-tests.sh now runs each test from tests/.
- Chapter 13: a block being LOADed could lose its buffer to the blocks
  it asked for -- with eight buffers, the ninth BLOCK took the one
  being interpreted, and the interpreter read on in another block's
  text, in silence.  The buffer of the block being interpreted is now
  never taken.  And blocks UPDATE marked were lost when the program
  ended without FLUSH; BYE, and the end of the input, now write them
  through the kernel's new (BYE-HOOK), as gforth does, and a block
  that cannot be written gives exit status 1.
- Chapter 14: EKEY read three kinds of key wrongly.  A key with a
  modifier ending in a letter (ESC [ 1 ; 5 A, Ctrl+Up) was taken for
  K-HOME, the modifier passed over; a sequence with no name (ESC [ 11 ~,
  F1 on some terminals) gave its number, which EKEY>CHAR took for a
  character; and ESC followed by a character that began no sequence
  (Alt+x) lost the character.  Now modifiers are ORed in as
  K-SHIFT-MASK, K-ALT-MASK and K-CTRL-MASK, ESC [ 11 ~ to 14 ~ are
  F1-F4, an unnamed key gives $40000000, and the character after a
  lone ESC is the next EKEY's.
- Chapter 18: an undefined name was reported uppercased, as the
  interpreter's copy of it is (`dupe` as `DUPE ?`); (WORD) now keeps
  where the name began in the source, and the report copies it from
  there, as written.  The xchar words otherwise held to the standard
  and, where gforth 0.7.3 has them, to gforth.
- Chapter 19: the name kept for a -13 report (chapter 10) outlived the
  error it belonged to: after an undefined word was caught, a program's
  own -13 THROW later was reported with that old name.  It is now
  cleared when a CATCH begins and when the interpreter takes up a text.
  SEE of an unknown name wrote the name itself and then threw, so the
  report came out twice, run together; it hands the name to the report
  now, as the interpreter does.  SYNONYM made the new name before it
  found the old one wanting, leaving a CREATE'd word behind that gave
  an address; it looks the old name up first.
- Chapter 20: tube.fth's display list held 16,384 cells, a quarter of
  the service's 65,536, and DL, dropped what did not fit -- PRESENT's
  END with it, so the service refused the list and PRESENT, dropping
  the ior, lost the whole frame in silence.  The list is the service's
  size now, and a place is kept for END: a picture too long is drawn as
  far as the list goes.  forthc's demo copies the same words and had
  the same defect; it has the same fix.
- Chapter 21, forthc.  `HEX`, `DECIMAL` and `n BASE !` written in a
  definition changed the radix forthc read the rest of the source in,
  where the kernel changes `BASE` only when the word runs: `: F HEX 10
  . ;` printed 10, not A.  They act at run time there now.  forthc
  tried its own words and numbers before the program's names, so a
  program's own `.` or `CR` was passed over in silence, and after
  `HEX` a word named `ADD` was the number $ADD; the program's names
  come first now, and a name defined again means the later definition
  from then on, as in the kernel (it was refused).  `.` of the most
  negative number printed punctuation, and `,` or `VALUE` of it wrote
  assembly the assembler refused; both are right now.  compile.sh,
  after forthc refused a program, assembled the last run's `.s` and
  said it had succeeded; it removes the old output first now.  Top-
  level `BYE` ends the program as the kernel's does, where forthc read
  on, and a constant is a compile-time value at the top (`N ALLOT`) as
  a number is.  forthc/tests/lookup.fth.
- Appendix A, the limits.  The data stack was meant to be the first
  thing in the kernel's data, so that a push past its end writes into
  read-only memory and the engine stops it (interpret_loop says so),
  but the float and code-interpreter tables, and STATE, BASE, HERE and
  LATEST after them, had come to sit below it: an overflow of up to 203
  cells changed them in silence.  The two stacks are the first .data in
  kernel.s again, with a note that nothing may come before them.  And a
  program could not hold the 2,048 cells STACK-CELLS and
  RETURN-STACK-CELLS promise: the interpreter needs a few of each
  between words, so 2,046 pushes at the top faulted, and a recursion
  2,048 deep changed the data stack under it.  Each stack has 32 cells
  more for the interpreter.  `C"` of more than 255 characters stored
  the count modulo 256, and the definition ran into its own text; it is
  -18 now, as the interpreted `S"` is.  Status cases stack-full-fits,
  stack-overflow-stops, rstack-full-fits, cquote-too-long and
  cquote-longest.  Left as it is, and written down in the appendix: past
  its end the return stack still runs into the data stack, which only a
  check in every call would stop.
- Appendix B, what the standard leaves open.  At four of its ambiguous
  conditions the kernel did harm in silence, where a standard code was
  at hand.  `IS` and `ACTION-OF` wrote and read any word's second cell
  on: `IS` of a variable wrote past it into the next word, of a colon
  definition into its code.  They take a word DEFER made now, and
  another is -32, as `TO`'s is.  `:` and `CREATE` (and every defining
  word over it) with no name left made a definition with an empty one;
  -16 now.  `ROLL` with fewer than u+2 items read and wrote past the
  stack; -4 now, as `PICK`'s.  `IMMEDIATE` (and `COMPILE-ONLY`) after
  `:NONAME` marked the newest named word, an older one; it leaves it as
  it was now.  tests/test-ambiguous.fth.
- `CODE` and `;CODE` (added the same day, at the user's word): SLOW-32
  runs instructions only from its code region, which nothing may write
  (docs/SPEC.md 6.3), so the kernel cannot run machine code it has just
  assembled.  A code word's instructions go into data space and the
  kernel interprets them (tools/gen-codeinterp.py writes that part of
  kernel.s), each instruction done by the same instruction on the
  machine; forthc assembles the same source into its program as real
  instructions, and `tests/test-code.fth` holds the two together.  A
  loop of four instructions takes 137 an iteration interpreted, some 34
  times the native count (2026-12-19, slow32 -q's count); forthc
  has `CODE` but not `;CODE`, having no defining words.  `EDITOR` is an
  empty word list: the standard defines none of its words.
