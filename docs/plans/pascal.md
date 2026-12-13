# ISO 7185 Pascal, self-hosted, on SLOW-32

Status: **M6 and L1 done (2026-11-29): p7 compiles itself and Pascal-P5, and takes ISO 7185 level 1.**  The PAT prints what P5 prints; the PRT is held to recorded verdicts.  See `pascal/README.md` for what p7 takes.

## What and why

A Pascal compiler for ISO 7185 (1983) level 1, written in ISO 7185 Pascal,
that compiles itself on SLOW-32.  It is the tree's second self-hosting
chain, and the first that owes nothing to C or to stage08.

The order follows the one fort370 and cobc370 used.  The work lands in
`~/slow-32` first.  Only after that does a port fork into its own repo
(`~/pc370` or similar) with an S/370 code generator for MVS 3.8j.  That
goal sets the target dialect.  ISO 7185 is the 1983 standardisation of
Jensen and Wirth's language, and Jensen and Wirth is what Pascal on MVS
meant.  The Pascal installed on TK5 (`PASCAL.*` datasets) is Stanford
Pascal (SLAC, S. Hazeghi, version Oct.-79), the Zurich P-compiler with a
P-code to S/370 translator (ASMPCODE), packaged for MVS 3.8j by Gerhard
Postpischil.  (Earlier text here called it Pascal 8000; it is not.)  It
predates ISO.  Its own manual (`PASCAL.PASSRC(PASDOC)`) lists text files
only, files declared only in the main program, sets of 0..63, strings
of at most 64 characters, no `goto` out of a procedure, no `dispose`
(mark and release instead), and reals printed to 12 digits.

After that, the language is meant to grow toward Turbo Pascal: strings,
units, `uses`, `crt`-style I/O.  COBOL and Fortran grew the same way.
ISO 7185 is the floor, not the ceiling.

It also exercises the toolchain in ways C and COBOL do not (see
`user_language_choices`, the third test):

- nested procedures that reach outer locals, through static links or a
  display;
- `goto` out of a nested procedure into an outer one, which unwinds
  frames;
- sets as bit vectors (`in`, `+`, `*`, `-`, `<=`);
- variant records, subranges and range checks, `with`, procedural
  parameters, and file buffer variables (`f^`, `get`, `put`).

## Rules that keep the S/370 port possible

1. **The compiler's own source stays in strict ISO 7185 level 0.**  That
   holds even after the language it accepts grows toward Turbo.  No FPC
   extensions, no strings, no units in the compiler itself.  Then any ISO
   compiler can build it: FPC `-Miso` on the host today.  Stanford Pascal
   on TK5 cannot: p7 leaves through a `goto` out of its procedures, and
   uses sets of `char` and files Stanford Pascal does not have.  So the
   S/370 port bootstraps by cross-compiling itself, as p7 already builds
   itself here.
2. **One pass, Wirth style.**  Scanner, parser and symbol table, with
   code generated during the parse through Wirth's "items" (delayed code
   generation).  This is period-correct and small enough for a 24-bit MVS
   region.  Turbo Pascal was one-pass too, so the shape holds as the
   language grows.
3. **The code generator sits behind a narrow interface.**  ISO 7185 has no
   modules, so the compiler is built by concatenating source parts:
   `head.pas` (constants, types, the scanner), `gen-s32.pas` (the code
   generator), and `parse.pas` (the parser and the main program).  This
   works because Pascal needs every declaration before its use.  The port
   swaps `gen-s32.pas` for `gen-370.pas`; the rest is shared.
4. **The run-time interface is small and written down**, so pc370 can
   rewrite it in S/370 assembler without reading C.

## Shape on SLOW-32

- **Directory:** `pascal/`, in the tree's ordinary universe.  The front
  end may use anything on the host, but its output must not depend on
  the host.
- **Name:** `p7`, for ISO 7185.  `s32pc` and `ppcs32` are already FPC's.
- **Output:** SLOW-32 assembly.  slow32asm or `s32-as` assembles it, and
  the result is linked with crt0, `libp7.s32a` and libc.
- **Run-time:**
  - text I/O, with `write` and `read` of integer, real, char, boolean and
    string constants, field widths and `eof`/`eoln`;
  - file variables and program parameters (`input` and `output` are stdin
    and stdout, and other parameters bind to command-line names);
  - `new`/`dispose`, error stops (range, nil, case, file), and set helpers
    where they aren't inline.
  - It's written in C at first and built by stage08 cc, so the kit can
    carry it.  The parts that can be written in Pascal move into Pascal
    once the compiler can build them.

## Bootstrap and the self-host gate

1. Host `fpc -Miso` builds `p7` as a native program that writes SLOW-32
   assembly.
2. That `p7` compiles `p7.pas` into `p7.s32x`.
3. `p7.s32x` compiles `p7.pas` into `p7-2.s32x`, and `p7-2.s32x` compiles
   it into `p7-3.s32x`.  The gate requires the assembly of generation 2 and
   generation 3 to be identical, which is the same fixed point stage08
   keeps.

No binaries are committed.  FPC remains only the seed and an oracle.

## Oracles and gates

- **The PAT** (`iso7185pat.pas`, Pascal-P5, public domain).  It's one
  program that goes through each ISO 7185 feature and must print what it
  expects.  It's the main conformance gate.
- **The PRT** (P5's rejection tests).  Each is a program ISO says must be
  refused, and `p7` must refuse it.  The other side of strictness.
- **FPC `-Miso`** on the host, as the output oracle for our own tests and
  for random programs.
- **Pascal-P5 itself** (`pcom.pas` and `pint.pas`, several thousand lines of
  ISO Pascal).  `p7` compiles it, and the P5 it builds must then pass the
  PAT.  It's the large real program, as SQLite is for stage08.
- **Stanford Pascal on TK5**, later: the period compiler to match and beat
  on the S/370 side.
- The usual engine gates (four engines, memcheck) apply to `p7`'s output
  like anyone else's.

The P5 sources go under `~/refs/pascal-p5`, never git, the same treatment
as the other references.  P5 is BSD-2 where it differs from P4 and public
domain where it is P4's.  The PAT's own header says "All rights reserved".

### What M0 found (2026-11-29)

- **Pascal-P5** is cloned at `~/refs/pascal-p5/p5` (SourceForge git,
  f730c1c0, December 2022).
  - `source/pcom.pas` (6,771 lines) and `source/pint.pas` (3,168 lines) are
    the compiler and the interpreter.
  - `standard_tests/` holds the PAT (3,725 lines) and 427 PRT programs.
    Each comes with `.inp` (input), `.ecp` (P5's listing: error count and
    error numbers) and `.cmp` (P5's run output).  Some PRT cases are errors
    ISO lets an implementation leave undetected (variant checks, 6.5.3.3).
    P5 itself reports 0 errors on those, so they need a ruling one by one,
    not a blanket "must refuse".
- **The PAT's golden output** is `gpc/bit32/standard_tests/iso7185pat.cmp`:
  P5 with 32-bit integers (built by GPC), 1,353 lines.  It's the 32-bit
  reference.  A few lines are implementation-defined (default field widths,
  real formatting) and are masked rather than matched.
- **FPC 3.2.2 `-Miso` cannot compile the PAT.**  It has three ISO gaps,
  each found by bisection:
  1. `label 0` sends FPC into an endless loop in `LABEL_DEC`.  ISO allows
     labels 0 to 9999.
  2. A comment opened with `{` and closed with `*)` is legal ISO (6.1.8:
     either opener, either closer).  FPC holds out for the matching closer
     and swallows the code that follows.
  3. A `goto` from a procedure to a label in the main program is refused
     ("Interprocedural gotos are allowed only to outer subroutines").
  So FPC stays the seed that bootstraps `p7` and an oracle for our own small
  tests, and the compiler's own source avoids those three things.  The PAT
  is judged against P5's recorded output, not against FPC.

## Milestones

- **M0:** P5 in `~/refs`.  Host FPC `-Miso` runs the PAT, which checks the
  oracle itself.  `pascal/` skeleton and test harness.
- **M1 (done 2026-11-29):** integer, boolean, char, constants and variables;
  `if`, `while`, `repeat`, `for`, `case`, local `goto`; procedures and
  functions, nested, with value and `var` parameters, through static links;
  `write`/`writeln`.  17 tests: 7 programs that print what FPC's builds
  print (one hand-checked where FPC is wrong), 2 run-time errors, 8 programs
  that must be refused.  Clean under `slow32 -m`.

  Decisions made along the way:
  - The run-time library is built by clang for now, in the tree's ordinary
    universe.  Building it with stage08 cc, so the kit can carry it, comes
    with the kit.
  - p7 stops at the first error, as Turbo Pascal does.  The listing goes to
    `output`.  The assembly ends with `# p7: 0 errors`, which `compile.sh`
    checks.  Since 2026-12-13 a compile with an error ends with the exit
    status 8 and an empty assembler file (`halt(8)` under `$E+`, below);
    ISO 7185 itself has no way to set an exit status.
  - The default field widths are P5's: integer 11, boolean 5, char 1.
    Booleans print as `True` and `False`, P5's case.  The PAT golden is
    P5's.
  - Forward conditional jumps are a short branch around a `jal`, since a
    one-pass compiler can't know whether the target is within 4 KB.  A
    backward one is a single branch when it's in range.
- **M2 (done 2026-11-29):** enumerations, subranges, arrays (packed or not),
  records with variants, `with`, pointers with `new`/`dispose`, and sets.
  37 tests, all passing; the new programs print what FPC's builds print.
  Clean under `slow32 -m`.

  Decisions made along the way:
  - Sets are 32 bytes: 256 elements, bit k of word k/32.  `in` is inline;
    the other operators call the run-time library.  A constructor whose
    elements are all constant is data.  Any other set value is a temporary
    on the stack, addressed from r29 by how deep the stack has grown since
    the statement began, so set expressions need no registers.  Temporaries
    are released at the end of each statement and after each condition.
  - Packed arrays of char, boolean and byte-sized enumerations or subranges
    hold bytes.  Everything else is a word.  A packed record is laid out as
    an unpacked one (ISO lets `packed` be a hint).
  - `and` and `or` short-circuit.  ISO 7185 leaves it to the
    implementation; Turbo Pascal and FPC both do it, and programs written
    for them rely on it.
  - Index, subrange-assignment and nil-dereference errors are always
    checked.  There's no switch to turn them off yet.
  - `new(p, tags)` and `dispose(p, tags)` accept the tags and allocate the
    whole record.
- **M3 (done 2026-11-29):** real; text files, `read`/`readln`, `get`/`put`
  and `f^`; non-local `goto`; procedural and functional parameters;
  `pack`/`unpack`; the standard functions.  48 tests, all passing.

  Decisions made along the way:
  - `real` is a double, in an even-odd register pair; a slot is skipped when
    needed.  Arguments are laid out as words, a real's two at an odd word
    number, so the pairs line up; the callee copies its parameter words
    into one contiguous area.  Neither assembler takes `.double`, so the
    compiler makes the IEEE bits itself: exactly (one correctly rounded
    operation) for up to 15 digits and a power of ten up to 22, and within a
    few units in the last place beyond that.  The compiler's source does
    real arithmetic only for this, and S/370 will need its own (hex floating
    point).
  - Real output follows P5: default width 22, two exponent digits at least.
  - A file variable is 32 bytes the run-time owns, then `f^`.  Reading is
    lazy, and a text file's last line reads as ended even when it isn't
    (FPC differs; that test is hand-checked).  Program parameters bind to
    the command-line arguments in order; other files are temporary.
  - A procedural parameter is two words, the code address and the static
    link.  A `goto` out of a procedure walks the static links to the target
    frame and resets the stack pointer from that block's frame size.
  - The compiler's own source must never lean on `and`/`or`
    short-circuiting: an ISO compiler may evaluate both operands.
- **M4 (done 2026-11-29):** the PAT passes (`tests/run-pat.sh`: 1,346
  lines, P5's own output exactly, the same on the DBT, `slow32` and
  `slow32-fast`, clean under `slow32 -m`).  The PRT (`tests/run-prt.sh`,
  verdicts in `tests/prt-verdicts.txt`, a run fails when one p7 caught
  stops being caught):
  - all 349 programs P5 refuses at compile time, p7 refuses too;
  - of the 76 P5 stops at run time, p7 refuses 10 at compile time and
    stops 43;
  - the 2 P5 lets run, p7 lets run.

  The 23 run-time errors p7 doesn't catch, all ones ISO 7185 lets an
  implementation leave undetected:
  - **use of an undefined value (7):** P5 tracks definedness for every
    location.  `slow32 -m` does too, beneath the program, but program-level
    variables are zeroed `.bss` and a dead frame's bytes count as defined,
    so it doesn't see these;
  - **variant records (8):** a variant read when another is active, a tag
    changed under a `var` reference, tags that differ between `new` and
    `dispose`, a tag of a record `new` gave tags;
  - **pointers (3):** disposing a block a `var` parameter or a `with` still
    refers to, and a pointer used after `dispose` (`slow32 -m` reports
    that one);
  - **file buffers (2):** `f^` changed or advanced under a `var` reference;
  - **1909:** `(i = 1) and (a[i] = 'g')` with `i` out of range.  p7's `and`
    short-circuits (M2), so `a[i]` is never evaluated.
  Each would need hidden state on records, pointers or files.

  Checks M4 added: a `for` statement's control variable threatened
  (assigned, passed as `var`, read, reused, or assigned by any routine
  nested in its block); a `goto` into a statement that doesn't contain it;
  an identifier used before a local declaration of the same name; a
  function that never assigns its result; a component of a packed
  structure or a tag field passed as `var`; variant tags that miss a value
  of the tag type; a file in a value parameter or another file; a number
  running into a word (`42div`); string types exactly `char` with an
  integer index.  At run time: integer overflow on `+ - *`, `sqr`, `succ`
  and `pred` (3 to 5 instructions each, always on for now); `chr`, `succ`,
  `pred` and a `for` statement's bounds against their types; set elements
  outside a set's base; `trunc` too large; field widths and fraction digits
  below 1; `put` with `f^` undefined; `reset` of a file never written.
- **M5 (done 2026-11-29):** the self-host fixed point (`selfhost.sh`).  The
  FPC build compiles `p7.pas` (generation 1, 44,987 lines of assembly);
  that, assembled and linked, is `out/p7.s32x`.  On the DBT it compiles
  `p7.pas` to the same bytes, and so does the compiler built from those.
  It takes 0.05 seconds on the DBT (0.66 on `slow32-fast`), and the same
  output comes from `slow32` and from `slow32 -m`, which reports nothing.
  The two compilers also agree on every other program at hand: the 48
  tests, the PAT and the 427 PRT programs, assembly and messages alike.
  The harnesses take `P7=out/p7.s32x` to run with the self-hosted one.

  What self-hosting found in p7's own source:
  - `ldop`/`stop` were functions returning a packed array, which ISO
    forbids (FPC allowed them);
  - two loops read `o[9]` unless `and` short-circuited;
  - an array-size check overflowed 32 bits for `array [0..maxint]`.  FPC
    computes in 64 bits on aarch64, so its `-Co` never saw it; p7's
    overflow check did;
  - `gnew` left an item's type unset: harmless garbage under FPC, an index
    error under p7;
  - the line count at the end of a file without a final line end depended
    on the run-time library.
- **M6 (done 2026-11-29):** p7 builds Pascal-P5 (`tests/run-p5.sh`): the
  compiler `pcom.pas` (6,837 lines) and the interpreter `pint.pas` (3,237),
  after P5's own preprocessing for a 32-bit machine.  The p7-built `pcom`
  compiles the PAT to P-code byte-identical to what an FPC-built `pcom`
  writes.  The p7-built `pint` runs it and prints P5's recorded output, all
  1,353 lines; the only difference is the version line (the recording says
  1.4.x, this checkout 1.4).  An FPC-built `pint` misses on 1,319 lines,
  with its own real and boolean formats and more.  It passes with the
  self-hosted p7 too, and is clean under `slow32 -m`.

  What P5 found in p7, every one a wrong-code or wrong-type bug the tests,
  the PAT and the self-compile had all passed:
  - **a `with` field used as an argument of a call** was read through the
    `with` statement's register after the call's spill had reused it for
    the arguments.  A `with` record's address now lives in a stack slot,
    addressed by depth as set temporaries are, and each statement label
    resets the stack pointer from the frame, so a `goto` out of a `with`
    statement (or out of a routine) arrives with the stack right;
  - **a `real` `var` parameter's address** was loaded as a double pair;
  - **enumeration constants of an anonymous type** in a variable or
    parameter list (`array [1..n] of (a, b, c)`) were given the list's type;
  - **a range check of a subrange wider than maxint** (`-maxint..maxint`)
    overflowed in the compiler.
  Procedures now also have names in the symbol table (`pas_<name>_<n>`),
  so a fault address or a memcheck report says where it is.  Every
  statement checks that it left the expression registers as it found them.
- **L1 (done 2026-11-29):** ISO 7185 level 1, conformant array parameters
  (6.6.3.7, 6.6.3.8): value and `var`, packed and unpacked, the
  abbreviated form, any number of dimensions, passed on whole or a row at
  a time, as procedural parameters' parameters (congruity 6.6.3.6 e), in
  forward declarations, and under `pack` and `unpack`.
  - **Words.**  The first parameter of a specification passes its address
    and each dimension's low and high bound; the others, their address
    only, since one specification's actuals have one type.  A bound
    identifier is a frame word, read; it is neither a constant nor a
    variable, so it cannot be assigned, passed to a `var` parameter, or
    made a `for` control.  An element's size is a constant unless the
    element is itself conformant, when it is worked out from the bounds.
  - **Value conformant arrays** are copied by the callee, below its fixed
    frame, so the stack pointer is no longer a constant distance from the
    frame there: the prologue keeps it in a frame word, and a statement
    label or a non-local `goto` sets it from that word.
  - **Checks.**  Conformability is checked at compile time against a
    fixed array.  A conformant array passed on to a narrower schema has its
    bounds checked when the call is made.  An index is checked against the
    bounds the call passed; so is `pack`'s and `unpack`'s run of elements.
  - **What the standard refuses, refused:** a conformant array passed whole
    (or a row of one) to a value schema (6.6.3.7.2); actuals of different
    types in one specification; a conformant packed array of `char` used
    as a string (it has no string type, 6.6.3.7.1 note 3); a conformant
    array passed to a parameter of a fixed type; a packed schema with more
    than one index or a schema as its element; files in a value schema.
  - **Oracle.**  Neither FPC 3.2.2 nor Pascal-P5 takes conformant arrays.
    So the tests (`tests/l1`, `tests/l1err`) are hand-checked, and each
    answer is also worked out in the same program without conformant
    arrays and printed beside it.  The `goto` test was mutation-checked:
    with the label's reset from the frame word removed, the copy is
    overwritten and the test fails.
  - Writing the tests turned up mistakes only in the tests: three wrong
    hand sums; an actual whose bounds lie outside the schema's index type;
    a value array passed whole; and a conformant `char` array written as a
    string.  p7 refused each of the last three, as the standard asks.
- **Before the S/370 port snapshots (2026-11-29):** what the target
  decides moved behind the generator.  The scanner keeps a real literal's
  exact digits and power of ten, and the generator makes the constant
  (`gcreal`, `gcrealneg`, `gcrealint`; the realrec's meaning is the
  target's: IEEE here, hex float on S/370).  Every character constant's
  code comes from `gchar`, a string literal's through `gstrlit`.  Type
  sizes (`scalarsize`, `realsize`, `setsize`, `filehdr`) are in
  `s32/const.pas`, and storage rounding is the generator's `galign`.
- **Era extensions (2026-11-30), for pasc370:** what 1979-82 MVS Pascals
  (Pascal/VS, Stanford) had, taken only under `$E+`.  Off, p7 is strict
  ISO and the errors are exactly as before (`tests/ext/eoff.pas` uses all
  four words as identifiers).  A target's `ginit` may set `extend`; a
  comment `(*$E+*)` or `{$E+}` does too, and `$E-` clears it.  Stanford's
  form is followed, letters with `+` or `-` separated by commas, and the
  other letters are passed over.
  - `otherwise` in `case`, Pascal/VS's spelling: statements up to `end`,
    with or without a `;` before it, run where no constant matched in
    place of the run-time error.
  - `external` and `fortran` directives, outermost routines only.  The
    symbol's `ext` is 1 or 2, and the generator's `gextern(s)` hears of
    each.  A `fortran` routine takes no routine or conformant parameters,
    and cannot itself be passed as one.
  - `segment name;`: declarations with no statement part, then `.`.  Its
    outermost routines are exported (`ext` 3), bracketed by
    `gunitbegin`/`gunitend`.  `input` and `output` (`gstdfile`) are the
    program's, shared by its segments.
  - `reset(f, s)` and `rewrite(f, s)`, s a string: the file is bound
    to that name for the open that follows, through `gfname(f, s)`.  On
    SLOW-32 it is a host file (p7_fname, trailing blanks dropped); on
    S/370, a DD name.
  - `halt` and `halt(n)` (2026-12-13), the era's way to set a step's
    return code: the program ends there, through the generator's
    `ghalt`, with n (0 if none) as its exit status.  It is the halt of
    Turbo mode, known by its spelling where a statement begins and only
    when nothing of the name is declared, so a program's own `halt`
    stays its own.  p7 itself uses it: after `gfinish`, a compile with
    errors empties its assembler file and ends `halt(8)` (IBM's code for
    errors), so a make, a script or a job step can tell.  Emptied, not
    left as it was: FPC's halt does not write out a file's buffer, and
    the FPC build and the self-built p7 must leave the same bytes.
  - Names known outside must differ in their first `extlen` characters
    (31 here, 8 on S/370).
  - On SLOW-32 an exported or external routine is `p7e_name`, and the
    program defines `p7_input` and `p7_output`.  `fortran` is refused
    (error 107).  `compile.sh prog.pas out.s32x unit.pas ...` links
    segments, and a test's `NAME.seg` is linked with `NAME.pas`.
    Hand-checked tests are in `tests/ext` and `tests/exterr`.
- **Listing (2026-11-30), for pasc370:** `listing` (vars.pas), set by a
  target's `ginit` or a `$L+` option (and cleared by `$L-`).  It writes
  each source line to `output` as it is read, as the number (6 wide), two
  blanks, then the line, so an error's message follows the line it is
  in.  The scanner now reads a line whole into `srcline` (pieces of
  `linemax` for a longer one, listed as continuations) and serves
  characters from it.  Old and new p7 give the same bytes on all 547
  sources at hand.  Stanford's and P4's `l+` is the same letter, so
  P4's `pint.pas` lists.
- **After:** pasc370 carries p7 to MVS (begun 2026-11-30).  Turbo Pascal
  grows on top, one feature at a time, each with its own oracle:
  `docs/plans/turbo.md`.
