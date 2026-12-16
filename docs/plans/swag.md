# SWAG: Turbo mode on real programs

Status: **S0 to S5 done (2026-11-30).  TP 5.5's parts: p7 compiles 561 of 1,029, refuses 467 by name as the PC's, 1 gap.  TP 6/7's (held to FPC -Mtp): 128 of 189, 24 the PC's, 37 left, none of them TP's own language.  Runs: 207 of TP's programs print what TP prints, 44 of FPC's what FPC prints; none of the rest is wrong code.**

## What and why

T0 to T8 (`docs/plans/turbo.md`) built Turbo mode against probes written
for it and one Borland demo.  This plan holds it to code that people
wrote in the period: SWAG, the SourceWare Archive Group's collection of
Turbo Pascal programs, units and answers from the BBS and FidoNet years.
It was last released on 1997-11-29 and has 4,188 files in 57
categories.  The COBOL and Fortran fronts grew solid this way, against
NIST's suites and gfortran's corpus.  This one has an oracle for
every program: Turbo Pascal 5.5 itself, run under dos-monster.

The corpus is the copy at github.com/nickelsworth/swag (BSD unless a
file says otherwise).  It is kept in `~/refs/swag` and is not in git, as
the P5 and Borland sources are not.  The tools and the recorded verdicts
are in git under `pascal/tests/swag/`.

## The corpus, measured (2026-11-30)

`swag.py split` cuts each file into its programs and units.  A SWAG
file is often a message: a unit, then a program using it, then another
answer, and TP stops at the first `end.`.  Each unit is written under
its own name beside the programs, so both compilers find it, and the
cut gives 3,430 parts.

- TP 5.5 takes 1,029 of them: programs, and units that compile.  The
  rest are fragments, code for TP 6 and 7 (`$G+`, `asm`, Objects,
  Strings), Delphi and Windows, or lines past TP's 127 columns.
- 426 of the 1,029 use the real-mode PC: `Intr`/`MsDos` (245), `Mem`/
  `Port` (170), `Seg`/`Ofs`/`Ptr` (151), `inline` (85), `absolute
  $B800:0` (67), `interrupt` procedures (44).  `turbo.md` put these out
  of scope, and they stay there; S2 makes p7 refuse them by name.
- That leaves 603 parts in scope, 430 of them programs.  p7 compiles
  229 of the 603.

p7's commonest refusals on the in-scope parts, with their causes:

| Refusal | Cause |
|---|---|
| unresolved `main` (135) | a unit compiled alone is linked as a program: the harness's fault |
| `^H`, `^Z`, `^C` (25+) | Turbo's control-character constants are not scanned |
| `"0".."9":` in case (17) | case labels with ranges (TP's `a..b:`) |
| `#27+'['`, `t+t`, `[' '..'}']` (16) | constant expressions: strings, sets and reals |
| `SearchRec`, `FindFirst` (45) | the Dos unit's directory search |
| `double`, `extended`, `single` (14) | TP's 8087 types |
| `F[0] := c` (7) | a function's string result indexed on the left |
| `Word(H)` as a var argument, `T(A)[j]` (6) | variable casts in every variable position |
| `(* p} *)` | a `}` inside `(* *)` closes the comment; in TP it does not |
| control variable not local (12), threatened (6), result unassigned (3) | ISO rules TP does not have |
| `SetTextBuf`, `FileMode`, `ExitProc`, `GetFAttr`, `FSearch`, `FExpand`, `DiskSize`, `ChDir`, `GetFTime`, `Printer` | System, Dos and Printer pieces not written yet |
| labels past 9999, identifiers as labels | TP's labels |

## Milestones

- **S0, the harness.**
  - `pascal/tests/swag/swag.py`: `split`, then `tp` and `p7` (each
    compiles every part), then `report` (p7's refusals on what TP
    takes, grouped).  8 jobs; TP's sweep takes 25 s, p7's 30 s.
  - A unit compiled alone stops at its object (`compile.sh -c`).
  - The verdicts are recorded in `pascal/tests/swag/verdicts.txt`, one
    line a part: file names and verdicts only, no SWAG text.  `swag.py
    check` fails when a part that agreed stops agreeing, and names those
    that got better (`--update` records them).  This is the gfortran
    corpus gate's shape.
  - Each refusal is classed: `x86` for the real-mode PC (S2), `gap`
    for what p7 should take, `p7bug`.
  - p7 now names the undeclared identifier ("identifier not declared:
    seg"), which the classing needs and users want.

  **Done (2026-11-30).**  The first recorded verdicts:
  - TP takes 1,029 parts, and p7 418 of them.
  - 340 are refused for the real-mode PC and 271 are gaps.
  - The 135 "unresolved main" cases were the harness's: units now stop
    at their object.
  - p7 takes 62 parts that TP 5.5 refuses.  All of them are expected:
    lines past TP's 127 columns, TP 6/7 directives, and BP 7's
    additions (`const` parameters, `break`, a function called as a
    statement), which Turbo mode includes since T8.  They are recorded
    as `extra`.  A new `extra` is printed, so a lenient p7 is noticed.

- **S1, compile what TP compiles.**  The table above, in order of how
  many parts each item unblocks.  Each item is a test in `tests/tp`,
  held to TP as T0 to T8 were, before it counts.  Library pieces with no
  SLOW-32 meaning (`SwapVectors`, `Exec`) do what TP does when they
  fail, and say so in `turbo.md`.

  **First round done (2026-11-30): 418 -> 642 of TP's 1,029; 60 gaps
  left.**  Each item has a test held to TP unless it says otherwise:
  - The scanner:
    - `^M`-style control characters, a dereference after an
      identifier, `)` or `]`; `^T` in a type is a pointer (`tpcaret`).
      The code comes from the letter's place in `@A..Z[\]^_`, so it is
      the same on EBCDIC.
    - The two comment kinds are distinct: neither closes the other
      (`tpcomment`).
  - Case labels with ranges, repeated and overlapping as TP allows,
    first match taken (`tpcaret`).
  - Constant expressions (`tpconstx`):
    - strings, characters, string and character constants and `Chr`
      joined by `+`;
    - reals worked at compile time, through a new generator hook
      `gcrealop` (the double's pieces decoded, worked on the host,
      encoded; the self-build agrees bit for bit);
    - set constants, kept as bits;
    - typed string constants take the same joined expressions.
  - TP's rules in place of ISO's (`tplabels`, `tpforlev`):
    - a for statement's control may be a global, and may be assigned
      in its loop (an enclosing routine's local is still refused, as
      TP refuses it);
    - a function's result need not be assigned on every path;
    - labels may be identifiers.
  - System:
    - `FileMode` (0: reset opens read-only), `ExitProc` (the chain
      run at halt, at the end and on a run-time error), `ExitCode` and
      `ErrorAddr`.  A handler that clears `ErrorAddr` suppresses the
      message, as in TP (`tpexit`).  The run-time keeps these four
      (generator hook `gcvar`) and calls an exit procedure through an
      `asm` call that names every register p7 uses as clobbered.
    - `ChDir`, `MkDir`, `RmDir`, `GetDir`.
    - `SetTextBuf` (the run-time buffers on its own).
    - `System.name`.
    - TP 6's `far` and `near` directives, which do nothing here.
    - The 8087 types (`single`, `double`, `extended`, `comp`) are
      p7's real under other names; their sizes and TP's output digits
      for them differ.
  - Dos:
    - `FindFirst`/`FindNext`/`SearchRec`: matches sorted by name, `.`
      and `..` given (as DOS gives them in a subdirectory), directories
      size 0, hidden meaning a dot file.
    - `GetFAttr`/`SetFAttr` (read-only only), `GetFTime`, `FSearch`,
      `FExpand`.
    - `SetFTime` answers as TP does when it cannot (DosError 5);
      `DiskSize` and `DiskFree` say `maxlongint` for the current drive
      and C:, as -1 made programs think the disk was full (2026-12-15).
    - `tpdossrch` is hand-checked: TP under dos-monster upper-cases
      names and lists no `.`.
  - Printer: `Lst` writes to a file named `PRN`.
  - Crt: `C40`, `C80` and `Font8x8` (the screen stays 25 lines).
  - Smaller items (`tpswag1`): `^string`; arrays of char as strings
    whether packed or not; `FillChar` with any ordinal; `F[i] := c` on
    a function's string result; `f(...)^`; `SizeOf` of a `with`'s
    field; variable casts in `with` and as `var` arguments; one
    untyped `file` type; `$B+`.
  - Left (60):
    - 26 programs whose used unit is refused (S2 should class these
      by the unit);
    - `SwapVectors` and `Exec` (10): no processes here, so S2's;
    - `FileRec`/`TextRec` (6): TP's own record layouts;
    - constructors as boolean functions and `Fail` (3);
    - `Overlay` (3);
    - a handful of single cases.

  **Second round done (2026-11-30): 540 -> 556; 31 gaps -> 8.**  Each
  item is tested against TP (`tpctor`, `tpswag3`, and the refusal
  `tpfailx`):
  - **Constructors and `Fail`:** a constructor is a boolean function.
    It leaves true in the result slot every frame has, and `Fail`
    stores false and leaves.  `new(p, Init)` and `new(T, Init)` give nil
    when Init fails, the object disposed of.  An object with a
    constructor and no virtual methods has a table, as in TP, so
    `TypeOf` names it.  p7's link is 4 bytes, TP's 2, so `SizeOf` of
    such an object is 2 more here.
  - **System:** `InOutRes` (the run-time's I/O state, 16 bits as TP's)
    and `HeapError`.  On a failed allocation p7 calls it with the size:
    1 gives nil, 2 tries again, else error 203.  `RandSeed` now lives
    in the run-time, so a unit may use `Random` without the program.
    The C side calls `HeapError` through two globals named in its
    `asm`.  llc's register scavenger cannot give memory operands a
    register when nearly every register is clobbered: "Cannot scavenge
    register without an emergency spill slot", an LLVM backend defect.
  - **Char arrays of any bounds are strings** (`array[$73..$75] of
    char`, `array[0..5]`); string code counts their characters
    (`strcount`).
  - **A joined string constant past 255 characters** is cut there.
  - **Variable casts:** the same size, or an ordinal variable seen as a
    type no larger (`Word(l)` of a longint, `r(l)` of a 4-byte record).
    `tperr/tpcast` still holds, as TP refuses it.
  - **A descendant (or a pointer to one)** passed for its ancestor's
    value parameter: `compatible` was given the formal and the actual
    the wrong way round.
  - **ISO rules TP does not have:** an identifier (`char`) declared
    after its use in a block; a string's character as a `var`
    argument.
  - **`TypeOf`** of a variable reached through a method's implicit
    `with`.
  - **`Ptr(...)`** in a typed constant is refused as the PC's.
  - **`MSDOS` is defined** beside `VER55`, as in TP, so code written for
    TP under DOS is the code taken; `CPU86` and `CPU87`, the PC's, are
    not.
  - **The splitter** finds `program` and `unit` headers outside
    comments: a message that shows its demo program in a comment had
    its unit called a program.
  - **Left (8):**
    - TP's `FileRec`/`TextRec` (7), which needs p7's file record laid
      out as TP's and, for text device drivers (`InOutFunc`,
      `FlushFunc`), p7's text I/O dispatched through them: a milestone
      of its own;
    - one interrupt handler that the PC check meets only after a
      syntax error (`procedure absolute`).

- **S2, refuse the PC by name.**  `inline`, `interrupt`, `Mem`/`Port`,
  `Seg`/`Ofs`/`Ptr`, `absolute seg:ofs`, and `Intr`/`MsDos` beyond the
  cursor calls Dos has: "real-mode PC: not supported", not a confusing
  syntax error.  The verdict file counts them apart.

  **Done (2026-11-30).**  This was an undo as much as anything.  By the
  ruling below, the PC pieces T4 had added came out: `Port`/`PortW`
  (no hardware behind them), and Dos's `Registers`, `Intr` and `MsDos`
  (INT 10h's cursor shape, through ANSI).
  - p7 says "the PC's, not supported here: NAME" (error 123) for:
    - the names `Mem`/`MemW`/`MemL`, `Port`/`PortW`,
      `Seg`/`Ofs`/`DSeg`/`CSeg`/`SSeg`/`SPtr`/`Ptr`, `Intr`, `MsDos`,
      `Registers`, `GetIntVec`/`SetIntVec`, `Keep`, `Exec`,
      `SwapVectors`, `PrefixSeg`, `Test8087` and `inline`.  These are a
      symbol class of their own (`cpc`), so a program's own variable
      named `mem` or `port` hides one and works;
    - `Dos.Registers` written in full;
    - the `inline` and `interrupt` routine directives;
    - `absolute` at a segment:offset;
    - `{$L file}` (an object file of x86 code; `{$I}` include files
      are another matter, still "not yet");
    - `uses Graph`, `Graph3`, `Overlay` or `Turbo3`.
  - `compile.sh` now follows a `uses` list through `{$IFDEF}` branches
    (after a `uses` clause only a keyword may come, so a name means
    another branch's list).  A unit it cannot find is left to p7,
    which follows the conditionals and names the unit when it is
    really used ("unit not found: nosuch").
  - `swag.py` classes a part `pc` by p7's own message, its units'
    included.  Its report also names the parts whose text looks like
    the PC but which p7 refuses for something else first: 10 of them,
    all the small gaps of S1's list.
  - BREAKOUT: SCREEN's `SetCursorSpeed` (`Port[$60]`, the keyboard
    controller) and `Cursor.GetCursor`/`SetCursor` (`Intr($10)`) are
    the PC.  `run-tpdemos.sh` makes those four statements comments in
    the unpacked copy, and a `Registers` a record of the fields set.
    The game plays as before, with the cursor shown.
  - Tests: refusals `tppcmem`, `tppcinl`, `tppcabs`, `tppcint`,
    `tppcirq`.
  - The corpus: 104 parts that compiled through those T4 pieces are
    refused by name now.  p7 compiles 540 of TP's 1,029; 458 are
    refused as the PC's; 31 gaps are left for S1's second round.

- **S3, run what both compile.**  Each program that both compilers take
  and that needs no input is run under TP (dos-monster, with a time
  limit) and under p7.  Programs that use Crt are compared by screen,
  as `tests/tp` does.  A difference is a question, not a verdict: TP's
  6-byte real and decimal ties are known (`turbo.md`), and programs
  that read the clock or the environment differ legitimately.  Each one
  is classed and recorded beside the compile verdicts.  This is where
  wrong code shows up.

  **Done (2026-11-30).**  `swag.py run` takes every program both
  compilers build and compiles each again in its own directory, one
  copy for each compiler, so a file one writes is not the other's.
  - **How it runs and compares:**
    - Each program runs with no input and a 10-second limit: TP's .EXE
      under dos-monster (`-j -m 486`, an FPU for `$N+` code), p7's on
      the DBT.
    - Output past 1 MB (16 MB for Crt) is a flood; a loop at the end of
      its input stops there.
    - Crt programs are compared by screen.
    - Both sides are brought to DOS's bytes: dos-monster prints CP437's
      glyphs in UTF-8, ESC as an arrow, and a NUL as a blank.
    - Run-time error addresses are made lines.
    - `P7DELAY=0` makes Crt's `Delay` instant for the run (dos-monster's
      TP runs its delay loop fast).
  - **Classes (`swag.py runreport`):**
    - `same`;
    - `input`: dos-monster stopped TP waiting for a key, so the program
      needs input;
    - `nondet`: TP's own two runs differ;
    - `clock`: the program reads the clock or calls Randomize;
    - `nil`: p7 stopped with 204 on a nil dereference that TP lets
      through, reading and writing at DS:0;
    - timeouts and floods;
    - `differ`.
  - `swag.py runcheck` holds the classes to `tests/swag/run-verdicts.txt`
    and fails when a `same` part stops being one.
  - **What the runs found, fixed** (tests `tpswag2`, `tpstack`, `tpn87`,
    `tpkeys`, each held to TP but `tpkeys`):
    - `Val(s, v, c)` stores the code first and then the value, so
      `Val(s, i, i)` leaves the value, as TP does.
    - `Truncate` was never written: it always said error 5.
    - A real divided by zero is run-time error 200 in Turbo mode, not
      an infinity.
    - `$S+`, Turbo's default: each routine's prologue checks the stack
      against a limit the run-time sets 60 MB below main's (compile.sh
      links 64 MB), and passing it is run-time error 202, not a fault.
      `$S-` turns it off.
    - A file name's `\` is a directory separator.  An open that fails
      says why as DOS numbers it: 3 when the directory is not there, 5
      when the file is there but refused, else 2.
    - DOS's device names: `CON` is the console (as `''`), `NUL` is
      nothing, `PRN` and `LPT1`-`LPT3` are the file the Printer unit
      writes.  pasc370 maps them the same way on MVS.
    - `$N+`: reals are written as the 8087 writes them:
      - 15 digits in a field of 23, w - 9 in a field of w, at most 18;
      - a four-digit exponent;
      - 18 significant digits in fixed form;
      - E form from 10^36.
      Digits past a double's are not TP's when TP's value is an
      `extended`.
    - At the end of its input, `KeyPressed` is true and `ReadKey` gives
      ^Z (26).  On SLOW-32 the keyboard is the input, and once it has
      ended no key will come; a program waiting on `KeyPressed` goes on
      rather than spinning.
  - **What is left, and why it is not p7's:**
    - The 384 programs: 224 `same`, 101 `input`, 22 `nondet`, 2
      `clock`, 2 `nil`, 8 stopped or timed out on one side or both (TP
      too slow under dos-monster for four), and 25 `differ`.
    - The 25 that differ:
      - 19 are the host: directory listings (TP's directory holds
        TPC.EXE), drives and `C:\` paths, `MemAvail` and the heap's
        size, a program reading its own .EXE header, a search through a
        file whose bytes differ, and pointer arithmetic on a segment's
        offset word.
      - 2 are TP's Crt drawing control characters as glyphs, where p7
        sends the byte to the terminal.
      - 3 are TP's 6-byte real: a last digit, and its range (205 where
        a double has room).
      - 1 is an `extended`'s 18th digit.
  - **Found, and fixed afterwards (2026-11-30):** `gcreal`, the
    generator's decimal to double, was not correctly rounded.  It kept
    17 digits and multiplied or divided by ten in host doubles, and
    2,369 of 3,032 test literals came out an ulp or more off, ISO mode
    too.  It now works exactly: the literal is num / den in 16-bit limbs
    (all ISO's 32-bit integers allow), scaled by a power of two until
    54 quotient bits fall out, then rounded to even on the remainder.
    Subnormals are redone at 2^1075.  `tests/run-realbits.sh` holds it
    to Python's float() bit for bit: the hard cases and 3,000 random
    literals for each of four seeds, none wrong.  ISO mode's output
    changed in three sources, each one constant's low byte (1e100
    among them, now the nearest double).

- **S5, TP's file records.**  `FileRec` and `TextRec` (the Dos unit's),
  which seven SWAG parts use: to read `RecSize`, to write text-file
  device drivers (a string as a text file, a memo field as one), and to
  turn an open text file into an untyped one by writing `Mode` and
  `RecSize`.
  - In Turbo mode a file variable is TP's record:
    - 256 bytes at offset 0, TP's `TextRec` layout (a `FileRec` is its
      first 128): Handle, Mode, BufSize or RecSize, Private, BufPos,
      BufEnd, BufPtr, OpenFunc, InOutFunc, FlushFunc, CloseFunc, UserData,
      Name, Buffer;
    - then p7's own state, as in ISO mode.
    The generator gives the run-time the address past the record
    (generator constant `tprec`), so the run-time's view of a file and
    ISO mode are unchanged.  `SizeOf` a file is p7's state more than
    TP's.
  - The run-time keeps TP's fields true: Assign sets Mode to fmClosed,
    BufSize or RecSize to 128, BufPtr to Buffer, Name, and the four
    functions to its own.  An open sets Mode and Handle, a typed or
    untyped file's RecSize.  Close sets Mode to fmClosed.
  - Device drivers: when a text file's OpenFunc is not the run-time's,
    Reset, Rewrite and Append set Mode and call it, and that file's
    reads and writes go through BufPtr, BufPos and BufEnd.  InOutFunc is
    called when the buffer is empty or full, FlushFunc at the end of each
    Read, Readln, Write and Writeln, and CloseFunc on Close (InOutFunc
    first for output), as TP's Programmer's Guide lays it out.  A driver
    is a p7 function of the record, called from C as exit procedures
    are.
  - An untyped file's operations read Mode and RecSize from the record,
    so the "untyped for a moment" trick works.  The text file's FILE
    underneath is shared, so positions stay consistent.
  - Tests are held to TP: a string device, a counting device, RecSize,
    and the Mode/RecSize switch.

  **Done (2026-11-30): 556 -> 561, the gaps 8 -> 1.**  `tpdrv`, held to
  TP, has:
  - an output driver collecting into a string;
  - an input driver serving lines from one, with ReadLn of strings and
    integers and Eof;
  - Mode, RecSize and Name from ordinary files;
  - SWAG's switch to untyped (`file absolute t`, `FileRec absolute`)
    with a BlockRead.

  The parts:
  - **Layout:** generator constant `tprec` (256) and `gfaddr`, which
    every file hook now uses.  The standard files, local files and
    program parameters are offset too.  `text` grows when
    `{$MODE TURBO}` is read.  The Dos unit declares `FileRec`,
    `TextRec`, `TextBuf` and `fmClosed`..`fmInOut`.
  - **The run-time owns the record:**
    - Assign fills it in, with the run-time's own four functions;
    - opens set Mode, Handle and (typed and untyped files) RecSize;
    - Close sets fmClosed;
    - input and output are given theirs when Turbo mode is set
      (`p7_mode`).
    The generator initializes none of it.
  - **Drivers:** a program's OpenFunc makes the file a driver's (p7's
    mark in Private).  Reads go through BufPtr, BufPos and BufEnd with
    InOutFunc, a ^Z ending them.  Writes fill the buffer and call
    InOutFunc when it is full.  Writeln gives the driver TP's CR LF.
    The new `p7_tend`, at each Turbo text statement's end, calls
    FlushFunc.  Close calls InOutFunc for output, then CloseFunc.  The
    run-time calls a driver through `p7fn1`, the one-argument bridge
    HeapError now shares.
  - **The untyped switch:** `tpfollow` reads Mode and RecSize before an
    untyped operation and before each text read, putting a read-ahead
    character back.  So BlockRead and Seek on the overlaid untyped file
    work, and reading resumes when Mode is put back.
  - **Small fixes on the way:**
    - `private` (and `public`) are directives, names elsewhere, as in
      TP; TextRec has a field Private;
    - `methodhead` put the method's name over the token after it, a
      latent bug that a field or `private` after a method showed;
    - an `absolute` file variable is no longer initialized or closed by
      its routine.  Before, a local one zeroed the file it aliased on
      entry;
    - `(p)^` and `File(v)` are variable references (SWAG's
      `FileRec((@F)^)`, `FilePos(File((@F)^))`);
    - a file variable may be cast to a record no larger: TP's record is
      at its start.
  - **Differences:**
    - TP reads native text files in 128-byte blocks, so its FilePos
      after a ReadLn is a block ahead, and its BufPos and BufEnd say by
      how much.  p7's position is the logical one with BufPos and
      BufEnd 0, so SWAG's correction (`FilePos - BufEnd + BufPos`)
      gives the same answer on both.
    - Handle is the host's descriptor.
    - `SizeOf` a file variable is p7's state larger than TP's.
  - The run harness now classes every program that reads the clock as
    `clock`, alike or not.  28 of them had been `same` by chance from
    run to run.

- **S4, TP 6 and 7.**  SWAG parts that TP 5.5 refuses for TP 6 and 7's
  syntax, held to FPC `-Mtp` as `tests/tp7` is (`swag.py fpc`).
  Measured (2026-11-30): FPC takes 748 parts (fewer than TP: it has no
  `Mem`, `Port` or `inline` on this host either).  189 of them are parts
  TP 5.5 refuses, and p7 compiles 102 of those.  33 of the 189 are only
  TP 5.5's 127-column limit.  The other 87 need:
  - **S4a, the harness and small items:** FPC's verdict beside TP's in
    `verdicts.txt` (the oracle is TP where TP takes a part, else FPC);
    units that use each other through their implementations' `uses`
    (TP allows it, compile.sh refuses: 6); `OpenString`; single cases.
  - **S4b, `PChar` and the Strings unit** (BP 7; 9 parts): `PChar` with
    its extended syntax (string literals and zero-based char arrays as
    PChar, `p[i]`, `p + n`, `p - q`), and the unit's functions.
  - **S4c, the Objects unit** (TP 6; 16 parts): TObject, TCollection,
    TSortedCollection, TStringCollection, PString, and as far as SWAG
    needs, streams.
  - **S4a and S4b done (2026-11-30): 102 -> 118 of the 189.**  `tests/tp7`
    gains `bpvarref`, `bptcaddr`, `bpelemad`, `bppchar` and `bppchar2`,
    each printing what FPC prints:
    - **The harness:** `swag.py fpc`, and FPC's column in
      `verdicts.txt`.  `check` reports the TP 5.5 parts and the FPC-only
      parts apart.
    - **BP 7's syntax:**
      - `{$K}` and `{$W}`;
      - untyped `const` parameters;
      - an unused label;
      - `Pointer(@x)^` and `f(x)^` as variable references;
      - typed constants holding `@v`, `@a[i, j]` and routines;
      - a NUL in the source, as a blank.
    - **`PChar`:**
      - the type;
      - string literals (which now end with a #0 in data) and
        zero-based char arrays where a PChar is wanted;
      - `p[i]`, `p + n`, `p - q`, `Inc`/`Dec`;
      - Write and Readln of one.
      A zero-based char array is written, read and taken into a string
      expression up to its #0.  That is BP 7's way, and TP 5.5's for
      every array without a #0 in it (TP 5.5 writes past one).  A
      zero-based array typed constant may be given fewer characters.
    - **The Strings unit:** all of BP 7's, in Pascal on PChar
      (`units/strings.pas`).
    - **Left for later:** units that use each other through their
      implementations (TP allows the cycle, p7 reads one stream of unit
      texts: 6 parts, which need Objects too); FPC's own leniencies
      (Inc of a pointer, strings past their type's length, `$apptype`).
  - **S4c done (2026-11-30): 118 -> 128.**  `units/objects.pas`, TP 6's
    Objects unit as BP 7 has it, written for p7 from Borland's documented
    interface (`bpobjects`, `bpopenst`):
    - **TObject:** Init zeroes the fields, the table's link kept.
      TPoint and TRect.
    - **TCollection and its sorted, string and PChar kinds**, with
      Load/Store.  ForEach, FirstThat and LastThat call a procedure local
      to their caller: the static link is the caller's frame, saved in
      their own (`r30 - 8`), passed in a few lines of SLOW-32 assembly.
    - **TStream, TDosStream and TBufStream**, with Get and Put through
      RegisterType.  A TStreamRec's VmtLink is the table's address, and
      TP's idiom for it, `Ofs(TypeOf(T)^)`, is taken in a typed constant
      to mean just that (`Ofs` is otherwise the PC's).  `@T.Load` in a
      typed constant is the method's address.
    - **PString, NewStr, DisposeStr, Abstract.**  `RunError` is new.
    - **OpenString.**
    - **Fixed on the way:**
      - `hasfile` walked an object's methods as fields (p7 itself
        stopped with an index out of range);
      - a method's locals and parameters now hide its object's fields
        (its implicit with).
  - **S4's runs (`swag.py run4`):** each FPC-only program both build,
    FPC's native program against p7's.  44 print the same.  12 read the
    clock.  19 are Crt programs, whose screens FPC's Crt cannot place
    with no terminal, so it is no oracle there.  2 differ only in how
    reals are written (FPC's own form).  The rest stop on one side or
    differ for the host.  The runs found two things for p7: a typed
    constant of an object type with virtual methods had no link to its
    table, so its first virtual call jumped to nowhere (fixed;
    `tpobjconst`, held to TP 5.5); and `ChDir('')` is no error, as in
    TP (FPC differs on `MkDir('')`, TP and p7 agree).
  - **What is left of the 189 (37), none of it TP's own language:**
    - units that use each other (6);
    - Delphi's SysUtils and `$apptype` (3);
    - Turbo Vision (5);
    - FPC's leniencies (Inc of a pointer, strings past their type);
    - three `{$L}` units declaring their external routines twice;
    - a few single cases.
  - Refused still: what FPC takes here but is the PC (`{$L}`,
    `SwapVectors`, `interrupt`, `Ptr`, `GetIntVec`).  Out of scope:
    SysUtils (Delphi's) and Turbo Vision (Views, Menus, Drivers: an
    application framework, not the language).
  - Runs, as S3, against FPC's programs, once compiling is done: its
    reals are written in its own format, so those are compared apart.

Not planned, by ruling (2026-11-30): the PC.  p7 carries Pascal the
language, on SLOW-32 and, through pasc370, on MVS.  It does not carry
the PC: no `$B800` text screen as memory, no `Mem`/`Port`, no
emulated interrupts.  The user's words: "We're not trying to emulate a
PC on the mainframe.  That might be interesting in the way you might
run doom on a Minecraft server, but not useful."

## Gates

All of T0 to T8's gates, every milestone: the ISO identity check (an
intended message change is checked by reading the difference), selfhost,
`run-tests` with both compilers, PRT, PAT, P5, `run-tpdemos`, and
memcheck.  From S0 on, `swag.py check` is a gate too, after any change
to p7's front end, the generator or the run-time.
