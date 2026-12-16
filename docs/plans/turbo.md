# Turbo Pascal in p7

Status: **T0 to T8 done (2026-11-30): the plan's Turbo Pascal is in.**  Turbo Pascal 5.5's own
object-oriented demo, BREAKOUT, compiles off the disk and plays
(`tests/run-tpdemos.sh`), but for four statements of its SCREEN unit
that drive the PC itself, which p7 does not carry (`swag.md`, S2).  Turbo mode exists, with
Turbo's integers, everyday language, strings, files and units (Crt and
Dos among them), and its tests are held to Turbo Pascal 5.5's own
output, or its screen.  p7 is ISO 7185 level 1 and
self-hosted (`docs/plans/pascal.md`).  pasc370 carries it to MVS 3.8j,
with the era's MVS extensions under `$E+`.

## What and why

The ISO plan says ISO 7185 is the floor, not the ceiling.  This is the
ceiling for now: the language of Turbo Pascal 5.5, then the language
additions of Turbo/Borland Pascal 6 and 7.  For SLOW-32, Turbo Pascal
is what "Pascal" means to anyone who wrote it in the 1980s, and that
memory is the point of the exercise.

Out of scope:
- what in Turbo was the PC's rather than the language's: `inline(...)`
  machine-code bytes, `Port[]`, `Mem[]` at real-mode addresses,
  `interrupt` procedures, overlays, and the Graph unit (BGI).
- Delphi (Object Pascal with classes, exceptions and long strings) is a
  possible next ceiling, on SLOW-32 at least.  It is not part of this
  plan.

## One front end, both machines

The user asked whether SLOW-32's Pascal must outgrow MVS's, given MVS's
memory.  The answer here is no, for anything up to Turbo Pascal 7.

- Turbo Pascal 5.5's command-line compiler, `TPC.EXE`, is 61,926
  bytes.  It ran in a 640 KB PC.  The language is not what made later
  compilers big: their passes, their whole-program representations and
  their optimisers did.
- p7 is the same one-pass shape as Turbo.  Today it is about 360 KB of
  SLOW-32 code (6,150 lines) and about 3.4 MB of tables.  The tables are
  generous: `seqmax`'s 200,000 entries alone are 1.6 MB.  A front end two
  or three times the size still fits an MVS 3.8j region below the line.

So the language stays the same on both machines.  What differs is what
truly belongs to a machine: the run-time units (Crt on an ANSI terminal
here, something else on a 3270), `asm` blocks (each machine's own
assembler), and file names.  If one feature someday will not fit on
MVS, the dialect switch lets a target leave it out.

The compiler's own source stays strict ISO 7185 (rule 1 of the ISO
plan), so any ISO compiler can still build it.

## The dialect

A target's `ginit` or the driver chooses Turbo mode, or a source says
so at the top with `{$MODE TURBO}` (FPC's spelling).  It is not a `$`
letter, because in Turbo every letter already means something.  In
Turbo mode, the `$` options take Turbo's meanings:

| Directive | Meaning |
|---|---|
| `{$R±}` | range checks |
| `{$I±}` | I/O checks |
| `{$I file}` | include a file |
| `{$L file}` | link an object file |
| `{$M ...}` | memory sizes |
| `{$B±}` | complete boolean evaluation |
| `{$V±}` | string var-parameter checks |

So `$E` and `$L` stop being p7's Stanford options there.  Turbo's
defaults apply, and they are not ISO's: range checks off, no
integer-overflow checks, short-circuit `and`/`or`.  ISO mode is
untouched.

**`integer` is 16 bits in Turbo mode** (the user's ruling, 2026-11-30:
"Pascal is what it is").  `shortint`, `byte`, `integer`, `word` and
`longint` are 8, 8, 16, 16 and 32 bits, as in Turbo.  Integer operations
are done in the operands' type and wrap as Turbo's do.  SLOW-32 has
`ldh`/`ldhu`/`sth`, and S/370 has `LH`/`STH`.  Without this, Turbo's own
test program (`sum = 705082704`) prints something else.

## Oracle

Turbo Pascal 5.5 itself, under dos-monster (`~/x86`).  Borland gave 5.5
away through its museum, and `~/x86/disks/tp55` already compiles and runs
there, from a script:

    dos-monster -V disks/tp55/TPC.EXE prog.pas    # then run PROG.EXE the same way

A test's expected output is what Turbo's build of it prints, recorded,
as FPC's builds are recorded for the ISO tests now.  The TP 6/7
additions have no free original, so FPC `-Mtp` is their oracle, with
FPC's known differences written down.

## Corpus

- The 5.5 disks hold their own: `DEMOS.ARC`, `OOPDEMOS.ARC`, the full
  source of TurboCalc (`TCALC.ARC`, a spreadsheet), and `TURBO3.ARC`
  (Turbo 3 compatibility units).
- SWAG, the public archive of Turbo Pascal code from the 1990s, is the
  large real-program corpus later, as ACAS was for COBOL.  It goes in
  `~/refs`, not in git.

## Milestones

- **T0, the switch and the oracle harness.**  `{$MODE TURBO}`, Turbo's
  `$` letters, and the run-tests path that records TP 5.5's output
  under dos-monster.

  **Done (2026-11-30).**
  - **Choosing the mode.**  TP 5.5 refuses `{$MODE TURBO}` (its error
    17), so a source shared with the oracle cannot name its own
    dialect.  `compile.sh --tp` and the test harness put the directive
    in front of the source's first line, which keeps the line numbers.
    A target's `ginit` may also set `turbo`.  `$MODE TURBO` turns range
    checks off, as Turbo has them.
  - **Directives.**  In Turbo mode `$R` works.  `$A`, `$D`, `$E`,
    `$F`, `$L`, `$N`, `$O`, `$S`, `$V` and `$B-` are taken, and `$M`
    is passed over.  `$B+`, `$I-`, `{$I file}` and `{$L file}` are
    error 110 (not supported yet), and any other directive is error
    109, as TP 5.5 has it.
  - **Turbo's ways.**
    - The program heading may be left out, and its parameters are
      passed over.
    - A `case` that matches nothing does nothing.
    - `mod` is the remainder, with the dividend's sign; only a zero
      divisor is an error.
    - A sign may begin a factor (`a * -b`).
  - **Writing.**  Integers and booleans are as wide as they need,
    booleans are `TRUE`/`FALSE`, and a string wider than its field is
    written whole.  The run-time hears of the mode through
    `p7_mode(1)`, called after `p7_init`.
  - **Reals, as TP 5.5 writes them.**  Rounded to the 6-byte real's
    40-bit significand, then rounded once, half away from zero, at
    the digit asked for or the 11th significant one, whichever is
    first, with zeros after.  `r:w` shows `w - 7` digits (1 to 10) in
    E form, and fixed form at most 11 decimals.  **Known difference:**
    a value that is an exact decimal tie at the rounding digit (0.35 to
    one place) can round the other way.  TP's 6-byte arithmetic sits
    a bit above or below the tie where a double does not, and no
    rounding rule fits all of TP's answers.  Against 655 TP outputs
    the ties are the only differences, and the tests leave them out.
  - **Run-time errors** use Turbo's numbers and its message, `Runtime
    error 201 at line 6.`, with p7's line where TP gives an address.
    The program exits with that number.  Checked against TP: 200, 201,
    106, 207.
  - **The oracle harness.**  `tests/tp` and `tests/tperr`, with names
    in 8.3 form.  `run-tests.sh --update` compiles each test with TPC
    under dos-monster, runs it there, and records its output and exit
    status.  The address in a run-time error is not compared.
    dos-monster echoes console input, so tests that read input wait
    for T3.
  - **Found on the way.**  `gindex` took the lower bound off the index
    inside its range check, so with checks off `a[i]` indexed from
    zero.  `tests/tp/tpindex` covers that path, and fails without the
    fix.
- **T1, the everyday language.**

  **T1a done (2026-11-30): the integer model, held to TP 5.5.**
  - **Types.** `shortint`, `byte`, `integer`, `word` and `longint` are
    1, 1, 2, 2 and 4 bytes; `maxint` is 32767, and `maxlongint` is
    there.  `char` and `boolean` are a byte, and enumerations a byte
    (two bytes past 256 values).  Records and arrays are packed to the
    byte, as Turbo lays them out (`sizeof` agrees).  Loads and stores
    take the type's width, signed or not; variables keep word-aligned
    slots.
  - **Arithmetic, as TP does it.**  An operation is done in the
    smallest of `integer`, `word` and `longint` that holds both
    operands' ranges, a constant operand counting as its own value.
    So bytes work as integers, `integer` with `word` goes to `longint`,
    and `w - 2000` stays a word.  The result wraps there, and nothing
    is checked for overflow.  `not`, `succ` and `pred` work in the
    operand's own type (`not b` is a byte).  A shift works in the left
    operand's type, and `shr` of a 16-bit value shifts its 16 bits.
    Every value sits in its register as its own 32-bit value: a 16- or
    8-bit result is cut and extended again (`gnorm`), and so is a
    narrow function's result.
  - **Constants.**  Constant expressions anywhere a constant goes
    (strings aside), folded in 32 bits, as TP folds them (`32767 + 1`
    is 32768).  Bit operations are folded in two 16-bit halves, so the
    compiler, itself ISO, never overflows.  Two oddities of TP's are
    kept: `sqr` of a constant is worked in 16 bits, while `abs` of one
    is folded.
  - **Syntax.**
    - `$` hexadecimal, up to 32 bits;
    - `_` in identifiers;
    - `shl`, `shr` and `xor`, reserved in Turbo mode only;
    - `and`, `or` and `not` of integers are bitwise;
    - a sign binds to its factor (`-16 shr 2` is `(-16) shr 2`).
  - **Routines:** `inc`/`dec` (with an amount), `hi`, `lo`, `swap`,
    `sizeof`.
  - **Known difference:** `sizeof(real)` is 8 (a double), not 6.
  - Tests `tpint`, `tpint2`, `tpint3` and `tpconst` print what TP 5.5
    prints.  ISO mode gives the same bytes as before on all 548 ISO
    sources.

  **T1b done (2026-11-30): the rest of the everyday language.**
  - **Strings.**  `#13` and `#$0D` character codes, and literals
    joined from parts: `'Hi'#33' there'`.
  - **`case ... else`**, with or without a `;` before the `else`.
  - **Declaration parts** in any order, as often as wanted.  Turbo has
    no `goto` out of a routine; p7 refuses one in Turbo mode (error
    111), as TP 5.5 does (its error 80).
  - **Typed constants**, `const name: type = value`: static variables
    with a first value, kept from call to call inside a routine.
    Scalars, reals, arrays `(1, 2)`, records `(x: 1; y: 2)` (fields in
    order, gaps zeroed), sets `[...]`, a string for an array of char,
    and `nil`.  The generator emits their data (`gdatabegin`,
    `gdatum`, `gdataspace`, `gdatareal`, `gdataend`).
  - **Routines.**
    - `exit`, a jump to a label before the epilogue that resets the
      stack as a statement label does; in the main program too.
    - `halt` and `halt(n)`, which close the files and end with status
      n.
    - `upcase`, `frac`, `int` and `pi`.
    - `random(n)`, `random`, `randomize` and `RandSeed`.  This is TP
      5.5's own generator, worked out from its sequences: `RandSeed :=
      RandSeed * 134775813 + 1`; `random(n)` is the high 16 bits mod
      n, and `random` is the seed over 2^32.  Seeded, p7 prints TP's
      numbers.
  - **A constant inside a type or a label** is a simple expression, so
    that `set of 0..15 = [...]` keeps its `=`.  A const part takes a
    full one.
  - **Harness note.**  dos-monster turns a program's CR LF into LF, so
    a test checks `#13#10` by its codes rather than printing it.
  - Tests `tptyped` and `tpmisc` print what TP 5.5 prints, and
    `tperr/tpgoto` is refused.

  Not in T1, for later: identifiers as labels; real constant
  expressions (`const two_pi = 2 * pi`); `^M` control characters.
  T1's original list:
  - Numbers and characters: `$FF` hex, `#13` character constants, and
    the integer types with their widths.
  - Operators: `shl`, `shr`, `xor`, and `not` on integers.
  - Declarations and statements: typed constants (initialised
    variables), `case ... else`, declaration parts in any order and
    repeated, and `exit`.
  - Routines: `halt`, `inc`/`dec`, `hi`/`lo`/`swap`, `succ`/`pred` on
    any ordinal, `upcase`, `random`/`randomize`, `sizeof`, and `frac`.
- **T2, strings.**  `string` and `string[n]`, length-prefixed: `s[0]`,
  `length`, `+`, `copy`, `pos`, `insert`, `delete`, `concat`, `str`,
  `val`, comparisons, and passing strings to and from `char`.

  **Done (2026-11-30).**
  - **The type.**  `string[n]` (1 to 255) and `string`: a length byte
    and n characters (`sizeof` is n + 1), in variables, records,
    arrays, typed constants and parameters.  `s[i]` is a char, and
    `s[0]` the length byte.  `''` is the empty string.
  - **Values.**  A string value that is not a variable's is made in a
    256-byte stack temporary, released with the statement, as set
    temporaries are.  A char, a literal or a packed char array is
    made a string when an operator, an assignment or a parameter wants
    one (`tostr`).  The left operand is converted in `leftop`, before
    the right is parsed, so p7's register stack stays in order.  A
    char compared with a string stays in its register and goes to the
    run-time as a char, so `ch = 'a'` keeps its ordinal comparison.
  - **Operations.**  `+` (cut at 255), the six relations
    (lexicographic, then by length), and assignment cut to the
    target's length.  The functions are `length`, `copy`, `pos` and
    `concat`; the procedures `insert`, `delete`, `str` (integers, and
    reals in TP's write format) and `val` (integers, `$` hexadecimal,
    reals; the code is the first wrong character's position).
    `write`, and `read` up to the line end, of strings.
  - **Parameters and results.**  A value string parameter is passed by
    address and copied by the callee only as long as it is.  A `var`
    string parameter takes a string of its very length under `$V+`
    (TP's default, its error 26), and any string under `$V-`.  A
    string function's result goes to a temporary the caller makes
    before it keeps its registers; its address is a hidden last
    parameter word.
  - **TP 5.5's edges, taken from its answers.**
    - `pos('', s)` is 1, and 0 when `s` is empty.
    - `copy(s, 0, n)` starts at 1.
    - `delete(s, 0, n)` counts its run from 0, so it removes `n - 1`
      characters.
    - `insert` cuts to the target's length.
    - `val` sets the variable to 0 on an error, takes leading blanks,
      and gives code 1 for an empty string.
    - `val('-5', w)` for a word gives 65531.
  - **Run-time.**  `p7_sasg`, `p7_sarr`, `p7_scat`, `p7_tcmp`,
    `p7_ccmp`, `p7_copy`, `p7_pos`, `p7_ins`, `p7_del`, `p7_stri`,
    `p7_strr`, `p7_vali`, `p7_valr`, `p7_wrt` and `p7_rdt`.
  - **Tests.**  `tpstr` and `tpstr2` print what TP 5.5 prints.
    `tpread` is hand-checked, since dos-monster echoes console input.
    Four refusals agree with TP's errors 25 and 26.
  - **Not yet:** constant expressions of strings (`const ab = 'a' +
    'b'`); string arrays and records compared as wholes; procedural
    parameters of string functions.
- **T3, Turbo files.**  `assign`, `close`, `append`, `erase`, `rename`,
  `IOResult` under `{$I-}`, `seek`/`filepos`/`filesize`, untyped files
  with `blockread`/`blockwrite`, and `read`/`write` of strings.

  **Done (2026-11-30).**
  - **Routines.**  `assign` (`''` is the console), `reset` and
    `rewrite`, `append`, `close`, `erase`, `rename` and `flush`.
    Typed files open for reading and writing both, with `read` and
    `write` of whole records from and to variables, `seek`, `filepos`
    and `filesize` in records, and writes into the middle.  Untyped
    `file` has a record size given to `reset`/`rewrite` (128 if none)
    and `blockread`/`blockwrite`, with or without a result count.
    `truncate` cuts the file at its position (since S5 of `swag.md`;
    it had always given error 5).
  - **Errors, TP's way.**  An I/O error does not stop the program; it
    sets a pending result, and later I/O does nothing until `IOResult`
    is asked, the screen's included.  So TP prints `100` and not
    `past end: 100`, and p7 does the same.  Under `{$I+}` the compiler
    emits `p7_iochk` after each I/O operation, which ends the program
    with `Runtime error 002 at line 26.`  The numbers are TP's: 2 not
    found, 100 read past the end, 102 not assigned, 103 not open, 104
    and 105 the wrong direction, 106 a bad number.  TP prints three
    digits, and so does p7 now.
  - **Edges, from TP's answers.**
    - `seek` past the end is no error; a read there is.
    - At the end of a text file, `read` of a char gives ^Z (26),
      `eoln` and `eof` are true, and `readln` is no error.
    - A text line ends at CR, an LF after it passed over (and at an LF
      alone, which is how p7 writes them).
    - A number followed by other characters is error 106.
    - Since 2026-12-15: a line end is read as CR and LF, a ^Z or the last
      character ends a text, a number is the token `val` takes, and
      `SeekEof` and `SeekEoln` are there.
  - **The bytes agree.**  Records are laid out as TP lays them out, so
    the files TP 5.5 and p7 write are byte for byte the same.  The
    tests print a record file's bytes, and they match TP's, down to a
    shorter string's leftover characters.  Reals aside: 8 bytes here,
    6 in TP.
  - **The oracle.**  These tests read and write named files, not the
    console, so dos-monster's echo of console input does not come into
    it.  `tpfile`, `tpfile2` and `tpcrlf` print what TP 5.5 prints.
- **T4, units.**  `unit`, `interface`, `implementation`, `uses`, and
  initialisation parts, one pass at a time, as Turbo compiled them.  A
  compiled interface file plays the part of a `.TPU`; its format is
  p7's.  The units are System (built in), Dos (the parts that mean
  something here: time, environment, files) and Crt (`ClrScr`, `GotoXY`,
  `ReadKey`, `KeyPressed`, `TextColor` and the rest, over ANSI).
  pasc370's `segment` stays: it is MVS's separate compilation.

  **T4a done (2026-11-30): units.**
  - **How p7 reads them.**  p7 is written in ISO Pascal, which cannot
    open a file by name, so `compile.sh --tp` gives it one text.  It
    finds each used unit as `NAME.pas` (any case) beside the program,
    in a `units` directory there, or in `pascal/units`, and follows
    each unit's own `uses`, dependencies first (units using each other
    are refused).  It writes `{$MODE TURBO}`, then each unit's text
    after a `{$UNITTEXT}` line, then the program after `{$MAINTEXT}`;
    each mark starts its text's line count again.  On MVS this is a
    SYSIN DD concatenation.  p7 reads a used unit's interface into a
    scope of its own, which stays open, and the scanner passes over
    its implementation to the next mark (`skipunit`).
  - **Separate compilation.**  Each unit is compiled to an object of
    its own, with the texts of only the units it needs ahead of it.
    Its interface variables, typed constants and routines are exported;
    the implementation's own are not.  Its initialisation (`begin ...
    end.`, or none) is a routine of its own, and the program's start
    calls every unit's, in the order the texts came.
  - **Names outside.**  The front end does not compose them: each
    export carries its unit and its place among the unit's exports
    (`syms[s].unit`, `syms[s].uord`, 0 for the initialisation), which
    every compilation counts alike from the same interface text, and
    the generator names it.  SLOW-32 writes `p7u_<unit>_<name>` and
    `p7i_<unit>`; S/370's 8-character names can be a short unit tag and
    the number (pasc370's request).  Unit names alike in their first
    `extlen` characters are refused.
  - **The language.**
    - `unit`, `interface`, `implementation` and `uses` (Turbo
      keywords).
    - `uses` after a program heading, or after a unit's interface or
      implementation.
    - An implementation may write a routine's heading again in full.
    - `unit.name` reaches a unit's own name past one that hides it;
      the last unit in `uses` wins where two export one name.
  - **Tests.**  `tpunit` and `tpunits` (units in `tests/tp/units`;
    TP builds them with `/M`) print what TP 5.5 prints, the order of
    initialisation included.  Three refusals: a unit not found, a
    missing `implementation`, and an interface routine with no body.
  - **Not yet:** a unit's implementation `uses` of a unit that uses it
    (TP allows that circle); every unit's interface is visible to a program, not only the
    ones its `uses` names.

    `{$I file}` came 2026-12-15: `compile.sh` puts the file's text in
    its place between `{$INCTEXT name}` and `{$INCEND line name}`, by
    which p7 tells an error at the file's own line.

  **T4b done (2026-11-30): ParamCount, ParamStr, Crt and Dos.**
  - **System.**  `ParamCount` and `ParamStr`.  `RandSeed` is the
    program's object, as `input` and `output` are (`gstdvar`), so a
    unit's `random` and the program's draw from one sequence
    (pasc370's catch).
  - **`external`** is taken in Turbo mode, without `$E+`: a unit's way
    to its run-time, `p7e_<name>` in C.
  - **Crt** (`pascal/units/crt.pas`, its C side in `p7rt.c`) on an
    ANSI terminal, 80 by 25 as TP's.
    - Once the unit starts, every character written to standard output
      goes through `crtout`.  It follows the cursor, keeps text in the
      window (and wraps at its right edge, to the next line at once, as
      TP does), and sends an SGR whenever `TextAttr` differs from what
      the terminal last had.  The unit hands its `TextAttr`'s address
      to the C side, so a program without Crt links nothing of it.
    - DOS's colours are mapped to ANSI's.  `ClrScr`, `ClrEol`, `GotoXY`,
      `WhereX`/`WhereY`, `Window`, `InsLine`/`DelLine`, `TextColor`/
      `TextBackground`/`High`/`Low`/`NormVideo`, `Delay`, `ReadKey` and
      `KeyPressed`.  `Sound` and `NoSound` do nothing.
    - TP's Crt output is buffered to the end of each write statement,
      so `WhereX` in a `writeln` sees the statement's start.  p7 has the
      same: a program using Crt calls `p7_wend` after each write
      statement.
    - Keys come from the term service, in raw mode while one is read.
      An arrow or function key's escape sequence becomes 0 and its scan
      code, TP's way; `KeyPressed` reads a key ahead, so that the end of
      piped input is no key.
    - **The screen oracle.**  TP's Crt writes to video memory, so
      dos-monster's `-D` dump of the text screen is the expected
      output.  `tests/ansiscreen.py` plays p7's ANSI onto an 80 by 25
      screen (xterm's deferred wrap, scroll regions) to compare.
      `tpcrt` matches TP's screen.  `tpkeys` is hand-checked, as keys
      reach TP through an echoing console.
    - A `Window` narrower than the screen is drawn again when it scrolls
      (ANSI cannot scroll part of a line), from the copy of the screen
      that `p7rt.c` keeps (2026-12-15).
  - **Dos** (`pascal/units/dos.pas`): `GetDate`, `GetTime`,
    `SetDate`/`SetTime` (refused: `DosError` 5), `DosVersion` (5.0),
    `EnvCount`, `EnvStr`, `GetEnv`, `FSplit` (separating at `\`, `/`
    or `:`, the extension from the first dot after the directory, as
    TP's), `PackTime`/`UnpackTime`, and the `DateTime`, `PathStr` etc.
    types.  `tpdos` prints what TP 5.5 prints where TP is
    deterministic.  `FindFirst`/`FindNext`, `Exec` and disk space are
    not there yet.

- **Units found by name (2026-11-30, pasc370's request for MVS).**  On
  MVS a user cannot build the stream: a compiler there finds a unit by
  member name in a library, as COBOL's copybooks are found.
  - p7 gains a fourth program file, `ulib`, read only when the text
    asks with the directive `$UNITLIB`.
  - Before the main text, p7 reads the text's own `uses` clause (a
    unit compiled on its own: its implementation's too).  Then, one
    member at a time, it reads each unit's interface `uses`, depth
    first, for the dependency order; a unit met again on its own path
    is "units use each other".  It reads each unit as the stream's are
    read, then `reset(src)` and the main text from its start.  The
    stream is unchanged.
  - Generator hooks `gunitopen(name, len)` and `gulibend`.  Both are
    ISO code, and pasc370 takes them as they are.  The library is
    members, each after a line of chr(28) (IFS, 0x1C in EBCDIC too)
    and the unit's name.  The name is compared without regard to case,
    with blanks after it allowed, and a name past 8 characters matched
    on its first 8, as an MVS member's is.  pasc370's run-time presents
    a partitioned data set on the ULIB DD this way.
  - `compile.sh --ulib` (or `P7ULIB=1`) builds such a library from the
    unit directories and compiles through it.  The whole suite passes
    both ways, with both compilers.

- **T5, pointers and procedural types.**  Untyped `pointer`, `@`,
  `GetMem`/`FreeMem`, `Mark`/`Release`, `MaxAvail`/`MemAvail`, value
  type casts (`integer(c)`), `absolute` over another variable,
  procedural types and variables, and `nil` for them.

  **Done (2026-11-30).**
  - **Pointers.**  `pointer`, which goes with every pointer type (its
    `p^` untyped); `@x` and `Addr(x)` (Turbo mode makes `@` address-of;
    in ISO it is `^`'s other spelling); `GetMem`/`FreeMem`;
    `Mark`/`Release`; and `MemAvail`/`MaxAvail` (a fixed 655360: the
    heap is the host's).  For `Release`, Turbo mode's heap gives each
    block a header on a list in the order the blocks came.  ISO mode's
    heap is untouched.
  - **Casts, as TP 5.5 has them.**  A type name and `(` is a cast.
    Between ordinals and pointers it is a value cast, cut and extended
    to the type's width (`byte(300)` is 44, `integer(65535)` -1).
    Anything else is the same variable seen as another type of its
    size (`rec(l).b`), with selectors after it, on either side of an
    assignment.  A cast between sizes is error 116, as TP's error 61.
  - **`absolute`** puts variables where another lies; `Move` and
    `FillChar`; untyped `var` parameters, used through casts, `@` and
    `Move`, or passed on.
  - **Procedural types.**  `procedure(...)` and `function(...): t` as
    types, their signature a routine symbol.
    - A variable is given an outermost routine, checked against the
      signature: a nested one is refused, as TP's error 143.
    - A call goes through it.  Its code address is kept in a stack
      temporary before the call keeps its registers, so arrays,
      records and fields of procedural variables are called alike.
    - They are parameters too, and `@f` gives the address held.
    - TP 5.5 has no `f := nil`, only `@f := nil` (its error 20).
  - **Tests.**  `tpptr` and `tpproc` print what TP 5.5 prints.
    Three refusals agree with TP's errors 61, 143 and 20.
  - **Found on the way.**
    - The empty-string test in `factor` read `tpstrs[0]` in ISO mode,
      where nothing had set it.  It had been 0 by luck since T2, and
      T5's new variables made it 2.  The ISO identity check caught it.
      It is now set for every mode.
    - `absolute`'s target shared a variable with the loop matching
      program parameters, so the second of `src, obj: text` became an
      alias.  Selfhost caught that one, as p7's own source is the only
      input with such a list.
- **T6, objects (5.5).**  `object`, inheritance, `virtual`,
  `constructor`/`destructor`, `new(p, Init)`, `dispose(p, Done)`,
  `TypeOf`, and the virtual method table.  `OOPDEMOS.ARC` is the test
  bed.

  **Done (2026-11-30).**
  - **Object types.**  `object`, `object(Ancestor)`, fields and then
    methods: `procedure`, `function`, `constructor`, `destructor`, and
    `virtual`.  An object type is a record that knows its ancestor;
    the ancestor's fields and methods are copied into its list.  A
    method is an entry whose routine is named `type.method` (a name no
    identifier can be), with `Self` its first parameter, a var
    parameter of the object type.  Object types are declared
    outermost (TP's error 148).
  - **The virtual-method table.**  Per type: the instance size, the
    size negated, then each virtual method's code address.  The
    link to it lies after the fields of the first type with virtuals,
    where TP puts it, but it is 4 bytes here (2 in TP), so `sizeof` of
    such an object differs.  An override takes its inherited slot; one
    that drops `virtual` is error 118 (TP's 149).
  - **Calls.**
    - `obj.m`, `p^.m`, `with obj do m`, and inside a method plain `m`
      (a method's block is in a `with` of its Self, nested routines'
      too).
    - Self's address is kept in a temporary before the call keeps its
      registers.  A virtual call loads its code address through the
      table.
    - `Type.m` calls an ancestor's method statically on the current
      Self.
    - A function method's own name on the left of `:=` is its result
      (`astarget`).
  - **Construction.**  The caller of `obj.Init(...)` or `new(p,
    Init(...))` sets the object's link before the constructor runs; an
    ancestor's constructor called as `TShape.Init` does not, so a
    circle stays a circle.  `new(PType, Init(...))` is a function too;
    `dispose(p, Done)` calls the virtual destructor, then frees.
    `TypeOf(type or object)` is the table's address.
  - **Compatibility.**  A descendant goes where its ancestor goes:
    assignment (which copies all but the target's link, as TP does),
    pointers, var parameters.
  - **Units.**  Object types in a unit's interface export their methods
    and their table (named after the type and a dot).
  - **On the way to BREAKOUT.**
    - Conditional compilation: `$DEFINE`, `$UNDEF`, `$IFDEF`,
      `$IFNDEF`, `$IFOPT`, `$ELSE`, `$ENDIF`, with `VER55` defined.
      A false conditional's text is passed over with strings, comments
      and nested conditionals minded.
    - A variant part's labels need not cover its tag type.
    - `@field` through a `with`.
    - `compile.sh` cuts a DOS text at its `^Z` (FPC's text input would
      take it for the end of p7's whole stream), and names the unit
      when one fails.
    - (Undone in SWAG's S2, 2026-11-30, by the user's ruling that p7
      carries Pascal and not the PC: `Port`/`PortW` with no hardware
      behind them, and Dos's `Registers`, `Intr` and `MsDos` for INT
      10h's cursor shape.  They are refused by name now.)
  - **Tests.**  `tpobj`, `tpobj2`, `tpobjunit` (with `units/objs.pas`)
    and `tpcond` print what TP 5.5 prints; two refusals.
    `tests/run-tpdemos.sh` unpacks OOPDEMOS.ARC from the TP 5.5 disks
    with Borland's UNPACK.COM under dos-monster (the demos are not
    ours to put in git) and builds BREAKOUT twice: as it comes (since
    S2, with SCREEN's Port and Intr statements made comments), and in
    its own self-playing Test mode.  It plays that one for 20 seconds
    and finds the game on the screen.  Clean under memcheck for a
    minute of play.
  - **Not yet:** `private` (TP 6); the other demos need BGI graphics
    or Borland's assembler `.OBJ` streams.
- **T7, `asm ... end`.**  A block of SLOW-32 assembly goes through to
  the `.s` as written.  Pascal names inside it are rewritten to their
  frame offsets or labels, and the register rules (which registers a
  block may use, where a function's result goes) are written down.
  `assembler` procedures too.  On S/370 the same block goes to IFOX00.
  Turbo 6 introduced this; its x86 code is the part left behind.

  **Done (2026-11-30).**
  - **`asm ... end`** as a statement, and **`assembler`** routines whose
    body is one asm block (a function's result left in r1, or r1 and r2
    for a real; the frame is made all the same, so parameters and
    locals are at their places).
  - **What the front end does.**  It reads the block's characters itself
    and gives the generator three things: text to write through, Pascal
    names as references, and the block's own labels.  The assembly
    syntax is the generator's, so the same block mechanism serves S/370
    with IFOX00's.  The first word of an instruction is its mnemonic.
    `rN` is a register, and a word after `%` (`%hi`, `%lo`) is the
    assembler's.  Other words that name something of Pascal's become:
    - a variable of the routine's own (`r30+off`) or a static one (its
      label), with `.field` chains adding offsets;
    - a constant's value;
    - a routine's label;
    - a type's size, or `type.field` a field's offset;
    - a function's own name, its result's place.
    An enclosing routine's variables are refused (error 119).  `@name`
    is a label of the block's own.  `$` hex becomes decimal.  Pascal's
    comments and `#` to the end of the line are dropped, and `;`
    separates instructions.
  - **The rules.**  A block may use r1 to r28 and r31 (between statements
    no expression register is live), and leaves sp (r29) and fp (r30) as
    they were.  A call from asm takes its arguments in r3 up; an
    outermost routine needs no static link.  Each line counts as eight
    bytes for p7's branch distances, which is never too few.
  - **Tests.**  `tpasm` is hand-checked (TP's asm is x86, so there is no
    oracle): an assembler function and procedure, a var parameter
    through its slot, a loop on a block label, statics through %hi/%lo,
    record fields by variable and by type, a call to a Pascal function,
    a function's result set in asm.  Two refusals.  Writing the test
    was a reminder that Turbo's `integer` is 2 bytes (`ldh`/`sth`).
- **T8, the Borland Pascal 7 language, against FPC `-Mtp`.**
  `break`/`continue`, open array parameters, `const` parameters,
  `{$Q+}` overflow checks, `High`/`Low`, `Include`/`Exclude`, and
  `private` in objects.  `PChar` and `Strings` are a later choice.

  **Done (2026-11-30).**  `tests/tp7` holds BP 7's tests; their expected
  output is FPC `-Mtp`'s (units from `tests/tp7/units`), as no free TP 7
  exists.
  - `break` and `continue`, standard procedures as BP 7 has them, in
    `while`, `repeat` and `for`.  Each loop knows where they go and its
    stack's depth, so a jump out of a `with` inside it pops the slot.
    Outside a loop they are error 121.  The labels are made in Turbo mode
    only, so ISO's code keeps its numbering.
  - `Include` and `Exclude` (`p7_sdel` beside `p7_sadd`).
  - `High` and `Low`: of an ordinal type, an array's index, a string
    (Low 0), an open array (Low 0, High the bound it was passed).
  - Open array parameters, `array of T`, value, `var` and `const`.  An
    open array is a conformant schema of one dimension with hidden
    bounds; any array of its element type is passed, as 0 and its count
    less one.  So indexing, the value copy and `High` are the conformant
    code's.
  - `const` parameters: a scalar by value, a structured one by its
    address, not copied, and any value of its type taken (a literal or
    a sum of strings).  Assigning one is error 122.
  - `inherited m`: the parent's method, called statically on Self.
  - `private` and `public` sections in objects.  A private entry of a
    type from a used unit's interface is hidden; the unit's own
    compilation sees it.
  - Extended syntax, `$X+` as BP 7's default: a function, or a function
    method, called as a statement drops its result.
  - `$Q+`: overflow checked in the operation's own width (16 bits for
    an integer's), run-time error 215 as TP 7's.  FPC checks other
    widths, so `bpq` is hand-checked.  TP 7's switch letters (G, P, T,
    X, Y) are taken.  `tperr/tpbaddir` now uses `$Z`, which neither TP
    has.
  - Asm blocks pass '...' strings through as written (S/370's C'..',
    X'..', =F'..'; pasc370's request).
  - Tests: `bpbasic`, `bpopen` and `bpprivate` print what FPC -Mtp
    prints.  `bpq` is hand-checked.  Refusals for a private field from
    outside (`bpprivx`), `break` outside a loop, and an assigned const
    parameter.
  - Not done: `PChar` and the `Strings` unit, which the plan left for
    later.

Each milestone carries its tests through both builds of p7 (FPC's and
its own), keeps ISO mode's gates exactly as they are (PAT, PRT, P5,
the self-host fixed point), and is clean under memcheck.  pasc370 takes
each when it chooses; nothing in Turbo mode changes what ISO or `$E+`
compile.

## Open questions

- **How Turbo mode is chosen.**  On the command line, by a directive,
  or by the source's first word (`unit` or `uses` cannot begin an ISO
  program).  The plan says both of the first two.
- **Crt's keyboard on SLOW-32.**  `ReadKey` without a line buffer needs
  raw terminal input through MMIO.  Is the emulator's terminal raw today?
- **Floating point.**  Turbo's `real` is the 6-byte Borland real.
  `single`, `double`, `extended` and `comp` need `{$N+}` (an 8087 or its
  emulation).  Default output (`writeln(x)`) differs between the two.
  The proposal is that `real` is a double here, written as Turbo writes
  a `real`, and the oracle tests that print reals take care.
