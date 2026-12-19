# SLOW-32 Forth Kernel

## Status
The stage01 bootstrap seed: an indirect-threaded kernel in SLOW-32
assembly plus a Forth prelude, hosting asm.fth / cc.fth / link.fth /
ar.fth and forthc.  Since the 2026-10-10 pass it passes the Forth 2012
test suite as gforth ships it (`tests/run-forth2012.sh`; see "Forth 2012
conformance" below); the kernel's own suite is `tests/run-tests.sh` (27
tests).  Since 2026-12-19 it has every word set of the standard, with its
extensions, and passes Gerry Jackson's full suite, floating point and
paranoia included (`tests/run-forth2012-suite.sh`).  The lists below are
the kernel's and the prelude's own words of the first passes; the
reference to the language as a whole is docs/manuals/forth.

## Architecture

- **Indirect threaded code**: IP points to a list of XTs; NEXT loads W = *IP,
  then the code address *W, and jumps to it.
- **Registers**:
  - `r26`: IP
  - `r27`: RSP
  - `r28`: DSP
  - `r25`: W
  - `r29`: System Stack (preserved)

## Primitives (Assembly)

- **Control**: `EXIT`, `EXECUTE`, `BYE`, `BRANCH`, `0BRANCH`
- **Stack**: `DUP`, `DROP`, `SWAP`, `OVER`, `>R`, `R>`, `R@`, `2>R`, `2R>`, `2R@`, `DEPTH`, `DSP@`, `DSTKTOP`, `PICK`
- **Arithmetic**: `+`, `-`, `*`, `/`, `MOD`, `/MOD`, `NEGATE`, `1+`, `1-`, `2/`, `S>D`, `D+`, `D-`, `UM/MOD`, `UM*`, `M*`
- **Logic**: `AND`, `OR`, `XOR`, `INVERT`, `LSHIFT`, `RSHIFT`
- **Comparison**: `=`, `<>`, `<`, `>`, `0=`, `0<`, `U<`
- **Memory**: `!`, `@`, `C!`, `C@`, `C,`, `2!`, `2@`, `MOVE`, `SEARCH`
- **I/O**: `EMIT`, `KEY`, `TYPE`, `.`, `.S`, `CR`, `(ACCEPT)` (the
  interpreter's line reader; `ACCEPT` is in the prelude)
- **Compiler**: `:`, `;`, `:NONAME`, `IMMEDIATE`, `,`, `ALLOT`, `[`, `]`, `CREATE`, `DOES>`, `S"`, `(S")` (S"'s compilation semantics alone, for POSTPONE and ABORT"), `."`, `C"`, `S\"`, `'`, `[']`, `LIT`, `CHAR`, `[CHAR]`, `RECURSE`, `POSTPONE`, `(UNDEFINED)`
- **Control flow**: `IF`, `ELSE`, `THEN`, `BEGIN`, `AGAIN`, `UNTIL`, `WHILE`, `REPEAT`
- **Loops**: `DO`, `?DO`, `LOOP`, `+LOOP`, `I`, `J`, `UNLOOP`, `LEAVE`
- **Variables**: `STATE`, `BASE`, `BASE!`, `LATEST`, `DP` (the pointer `HERE` reads), `NUMBER-HOOK`, `TIB`, `TOIN`, `NTIB`
- **Dictionary**: `IMMEDIATE`, `COMPILE-ONLY`, `DICT-CACHE-CLEAR` (FIND's lookup cache; MARKER runs it)
- **Parser**: `WORD` (standard: any delimiter, >IN past it, its own buffer), `(WORD)` (the interpreter's: blank-delimited, uppercased, into `word_buf`), `FIND`, `NUMBER`, `PARSE-WORD`, `PARSE-NAME`, `PARSE`, `INTERPRET`
- **Strings**: `COUNT`
- **Pictured Output**: `<#`, `HOLD`, `#>`
- **Exception**: `CATCH`, `THROW`
- **Search-Order**: `FORTH-WORDLIST`, `GET-CURRENT`, `SET-CURRENT`, `GET-ORDER`, `SET-ORDER`, `SEARCH-WORDLIST`, `WORDLIST`
- **System**: `ABORT`, `QUIT`, `EVALUATE`, `SOURCE-ID`
- **File**: `OPEN-FILE`, `CLOSE-FILE`, `READ-FILE`, `WRITE-FILE`, `DELETE-FILE`, `RENAME-FILE`, `FILE-SIZE`, `FILE-POSITION`, `REPOSITION-FILE`, `BIN`
- **Facility**: `MS`
- **Code words**: `(DOCODE)`, `(;CODE)` and the interpreter that runs a
  code word's instructions from data space (`CODE`, `;CODE` and the
  `ASSEMBLER` words are in the prelude; tools/gen-codeinterp.py)
- **Tube** (docs/TUBE.md): `TUBE-INIT`, `TUBE-OPEN`, `TUBE-CLOSE`, `TUBE-PRESENT`, `TUBE-INFO`, `TUBE-STATUS`, `TUBE-KEYS`
- **Other**: `HELLO`, `PROMPTS-ON`

## Prelude Words (Forth)
Loaded automatically from `prelude.fth` at startup:

- **Stack**: `ROT`, `-ROT`, `NIP`, `TUCK`, `2DUP`, `2DROP`, `2SWAP`, `2OVER`, `?DUP`
- **Arithmetic**: `ABS`, `MIN`, `MAX`, `2*`
- **Constants**: `TRUE`, `FALSE`, `BL`
- **Cell ops**: `CELLS`, `CELL+`, `CHARS`, `CHAR+`
- **Output**: `SPACE`, `SPACES`
- **Base**: `DECIMAL`, `HEX`
- **Memory**: `+!`, `FILL`, `ERASE`, `MOVE`, `BLANK`
- **Comparison**: `<=`, `>=`, `0>`, `0<>`, `U>`
- **Compiler**: `LITERAL`, `COMPILE,`
- **Defining**: `VARIABLE`, `CONSTANT`, `2VARIABLE`, `2CONSTANT`, `VALUE`, `TO`, `DEFER`, `IS`, `ACTION-OF`, `DEFER!`, `DEFER@`, `MARKER`, `BUFFER:`
- **Control flow**: `CASE`, `OF`, `ENDOF`, `ENDCASE`
- **Pictured Output**: `MU/MOD`, `#`, `#S`, `SIGN`, `U.`, `.R`, `U.R`, `HOLDS`
- **Core Arithmetic**: `SM/REM`, `FM/MOD`, `*/MOD`, `*/`, `>NUMBER`
- **Double-Number**: `D>S`, `DNEGATE`, `DABS`, `D0=`, `D0<`, `D=`, `D<`, `DU<`, `D2*`, `D2/`, `M+`, `M*/` (via `T*` `T/`), `D.`, `D.R`; `1.` `-7.` are double literals (`(DNUMBER)` on `NUMBER-HOOK`)
- **Strings**: `CMOVE`, `CMOVE>`, `/STRING`, `COMPARE`, `PLACE`, `-TRAILING`
  (`SEARCH` and `MOVE` are kernel primitives)
- **System**: `>BODY`, `SOURCE`, `WITHIN`, `ALIGNED`, `ALIGN`, `ABORT"`, `>IN`, `PAD`, `REFILL`, `NOOP`
- **Stack**: `ROLL`
- **I/O**: `.(` (immediate display)
- **Compiler**: `[DEFINED]`, `[UNDEFINED]`, `[IF]`, `[ELSE]`, `[THEN]` (nest, skip across lines)
- **System**: `ENVIRONMENT?` (the Core queries, `CORE`, `FLOATING`)
- **Search-Order**: `DEFINITIONS`, `ALSO`, `PREVIOUS`, `FORTH`, `ONLY`, `ORDER`
- **Comments**: `\` (backslash line comment), `(` (paren comment)

## Dictionary Structure

- **Header**:
  - `Link` (4 bytes): Pointer to previous word.
  - `Length` (1 byte): Name length, at most 31 (bit 7 = IMMEDIATE; bit 6 = smudged: `:` sets it, `;` clears it, so a definition cannot find itself and an aborted one is never found; bit 5 = compile-only: the interpreter refuses to run the word in interpretation state, -14 THROW).  A longer name is kept, and looked up, as its first 31 characters.
  - `Name` (N bytes): Name string (uppercase).
  - `Padding`: Align to 4 bytes.
  - `XT` (4 bytes): Execution Token (address of code).

## Bootstrap Mechanism
The `prelude.fth` file is piped to stdin before interactive input:
```bash
S32_STDIN_PREFIX=prelude.fth emulator kernel.s32x   # prelude first, then your terminal
```
During prelude loading, prompts are suppressed (`var_prompt_enabled=0`). The prelude's last line runs `PROMPTS-ON`, which enables the banner and the "ok> " prompt when the input is a terminal; a program fed on a pipe or from a file sees only its own output.

## Usage
```bash
cd forth && bash build.sh
```
This assembles, links, and runs the kernel with the prelude loaded.

## The Tube (vec words)

`tube.fth` is the 1987-desk fence post: the DVG names in their own
wordlist over the tube's `vec` mode. `MOVE` means "beam" only while the
`TUBE` vocabulary is in the search order; `PRESENT` appends `END`, ships
the display list, bumps the generation, and wipes for the next frame.
`GLASS-KEY` polls the viewer's make/break queue (key-downs only).

```bash
cat prelude.fth tube.fth > /tmp/pre.fth; S32_STDIN_PREFIX=/tmp/pre.fth ../tools/emulator/slow32-fast kernel.s32x
# in another terminal: ../tools/s32-crt-mac/s32-crt-mac   (or ../tools/s32-crt/s32-crt)
```
```forth
TUBE-ON .            \ -1 = glass ready; degrades to a message without a tube
ALSO TUBE
WIPE 2048 2048 MOVE 3000 3000 DRAW PRESENT
```

`ship.fth` is the demo the fence post asked for: a ship flown from the
glass (arrows rotate, up thrusts, ESC lands at `ok>`), whose words —
`SHIP`, `STEP`, `SHAPE` — are small and `DEFER`red so you can redefine
them at the prompt and `FLY` again with position, velocity, and heading
intact. The arcade stays on while you rewire it.

## Forth 2012 conformance (2026-10-10 pass)

`tests/run-forth2012.sh` runs the Forth 2012 test suite as gforth ships it
(coretest, coreext, coremore, dbltest, string, search, postpone, deferred;
GPL, so read from the gforth installation, never vendored) and passes, apart
from gforth's own `ROOT` wordlist (and, until the 2026-12-19 pass, the
floating-point items).  Getting
there changed behaviour that the stage01 tools had been written around:

- Comparisons (`=` `<>` `<` `>` `U<` `0=` `0<` and the prelude's) return -1
  for true, not 1; `SEARCH`'s flag too.
- `HERE` is the data-space pointer's value; `DP` is the variable (the old
  `HERE @` / `HERE !`).  `PAD` (`HERE 128 +`) used to land on the
  interpreter's resume cell.
- `FIND` returns `c-addr 0` when it fails and `xt 1` / `xt -1` when it
  succeeds (immediate / not).
- `WORD` is standard (any delimiter, `>IN` left past it, its own buffer);
  the interpreter and `'` `[']` `POSTPONE` `CHAR` `:` `CREATE` use `(WORD)`,
  which treats every control character as a blank.  The interpreter leaves
  `>IN` past the delimiter, so `S"` `."` `C"` `S\"` and `PARSE` start at
  the text itself and `.( x)` prints no leading blank.
- `:` is not IMMEDIATE, and smudges its header until `;`.  `RECURSE` is
  the way to recurse; cc.fth and asm.fth did it by name (fixed).
- `IF` ... `+LOOP` and `DOES>` no longer check STATE: executed from another
  word under `[ ]` they compile (`[ POSTPONE-+LOOP ]`).  Their headers carry
  the compile-only bit, and the text interpreter refuses to run such a word
  directly in interpretation state: `IF is compile-only`, `-14 THROW`
  (3.4.3.2; gforth says "Interpreting a compile-only word").  `COMPILE-ONLY`
  marks a definition the way `IMMEDIATE` does; the prelude's `CASE` family
  and `LITERAL` are marked.
- An undefined word is `-13 THROW`: the rest of the line is abandoned (and a
  definition in progress stays hidden); the message is held back when a
  `CATCH` is active.  `CATCH` saves and `THROW` restores the input source
  (an `EVALUATE` that throws no longer leaves the interpreter inside its
  string).
- `WHILE` leaves its forward reference under the loop start (orig dest),
  so `BEGIN .. WHILE .. WHILE .. REPEAT .. ELSE .. THEN` compiles.
- `.` is signed in every base (`HEX -1 .` printed `/`), `UM/MOD` keeps
  the 33rd remainder bit (`MAX-UINT MAX-UINT UM* MAX-UINT UM/MOD`), `*/MOD`
  rounds like `/` (symmetric), `FILL` takes a zero count, `NUMBER` rejects
  characters below `0`.
- Interpreted `S"` rotates four transient buffers; `POSTPONE S"` appends
  `(S")`, and `ABORT"` is built on it, so both compile under `[ ]`.
- `REFILL` sets `#TIB` and `>IN`; `[IF] [ELSE] [THEN]` skip across lines.
- `FIND` and `SEARCH-WORDLIST` go through a lookup cache: a direct-mapped
  table of 1024 {hash, wid, header, epoch} entries in front of the linked
  list, hits verified by name, misses remembered until the next definition.
  Loading cc.fth went from 112M to 39M instructions; compiling a 2,100-line
  C file with it from 826M to 753M (the rest is the compiler's own work).

## Bugs Fixed

- **Blank line EOF**: Empty lines (just `\n`) were treated as EOF. Fixed ACCEPT to return -1 on true EOF, and cold_start to check for -1 instead of 0.
- **INVERT 12-bit**: `not` pseudo-instruction used `xori rd, rs, -1` which only XORs bottom 12 bits (XORI uses zero-extended immediate). Fixed to use `addi r2, r0, -1` then `xor`.
- **MMIO output buffering**: Switched all output to `debug` instruction (immediate, unbuffered).

## Interactive use: the prelude goes in front of stdin, not through a pipe

The C++ engines (slow32, slow32-fast, slow32-dbt) honour `S32_STDIN_PREFIX=FILE`:
the guest's reads of fd 0 are served from FILE first, then from the real
stdin. So `S32_STDIN_PREFIX=prelude.fth emu kernel.s32x` gives a kernel with
the prelude loaded and your terminal behind it, and the emulator is the only
process on that terminal: BYE or Ctrl-D ends it, nothing lingers. The older
`cat prelude.fth - | emu kernel.s32x` left `cat` holding the terminal after
BYE (a shell waits for every member of a pipeline), and inside a container's
`-t` the two readers did not behave the same way twice. Pipes of files that
end (the test harnesses) are unaffected. qemu-system-slow32 has its own MMIO
implementation and no prefix; `s32forth` uses slow32-fast.

## Container

`slow32:forth` (`Dockerfile.forth` at the tree root, FROM `slow32:base`;
published as `hurriedreformist/slow32:forth`, amd64 and arm64) carries
this kernel -- assembled and linked in the image from `kernel.s`
by `build.sh`, which honours `S32_AS`, `S32_LD`, `S32_RT` and
`FORTH_RUN=0` -- with `prelude.fth` and `tube.fth`, and forthc (see
`../forthc/README.md`).  `s32forth` runs the kernel with the prelude
loaded, any files named, then stdin:

    podman run --rm -i slow32:forth s32forth              # a session
    podman run --rm -v $(pwd):/data slow32:forth s32forth prog.fth

`s32forth` is the emulator alone on the terminal with
`S32_STDIN_PREFIX` pointing at the prelude (plus any files named).
`tests/run-tests.sh` honours `EMU`, `S32_FORTH_KERNEL` and
`S32_FORTH_PRELUDE`, which is how ~/builder runs it inside the image
before pushing.
