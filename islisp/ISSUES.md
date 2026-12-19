# islisp/ -- open items and post-mortems

The in-tree engineering log for the ISLISP interpreter (see
`docs/plans/islisp.md`).  Cite entries as `islisp ISSUES-N`.

## Open

### 1. Performance has not been measured

The evaluator walks the read forms directly and re-expands every macro
form at every evaluation; variable lookup is a linear alist walk per
frame; every object is a `malloc`.  Nothing has been profiled.  The
plan's `bench/` (tarai and fib from the oracle's bench directory, counts
under both SLOW-32 builds) is the next step before any of it is touched.

### 2. `call-next-method` and `next-method-p` are special operators

The text makes them local functions with indefinite extent.  They are
implemented as special operators that find the method context bound
lexically in the environment, which gives the extent (a closure made in
a method keeps its context) but not the function value: `(function
call-next-method)` and `(apply #'call-next-method ...)` do not work.
The suite does not ask for them.

### 3. Binary streams carry bytes only

`open-*-file` accepts an element class of 8, 16, 32 ... bits and
`read-byte`/`write-byte` move one byte.  A 16- or 32-bit element
stream should move that many bytes per element (§27.3).

### 4. The reader keeps whole tokens before classifying them

A token is read with its escapes resolved and case folded, then tried
as a number; a symbol written as `|123|` is therefore the symbol, as it
should be, but a symbol such as `1+` relies on the number parser
rejecting it rather than on the §6 lexeme grammar.  Correct for the
suite; a lexeme-by-lexeme reader would be the proper shape.

### 5. `format` column tracking is per stream, not per line of input

`~&` and `~nT` use the column the stream's own writes left it at.  A
program that writes through two streams to one file, or that reads
from the terminal, confuses it.  §27.2 allows "at least one space" when
the column is unknown, which is what `~T` emits when already past the
column.

## Resolved

### 6. [RESOLVED 2026-10-12] `lisp/` retired

The Scheme-flavoured toy predated this front; it left the tree and the
kit when `islisp.s32x` went in (kit batch fourteen).

### 7. [RESOLVED 2026-10-16] Long-running programs ran out of heap on SLOW-32

A program allocating about two million conses with a few thousand live
died with "out of memory (object set)" in its 32MB heap; the host build
ran it.  The collector rebuilt its object-address set after every run
by freeing it and calloc'ing a new one.  The runtime's malloc is first
fit with the large blocks on a LIFO list (runtime ISSUES-30), so the
freed set was the first block the next small objects were cut from,
and each cycle took fresh heap for the set.  The set now keeps its
storage and is cleared in place; ten million conses run.
`tests/lists.lsp` is the case, and `regression/run-kit-islisp.sh` runs
it, with fib and objects, on every engine against committed output.

### 8. [RESOLVED 2026-12-18] Running islisp: the manual's chapter 2

Probed for chapter 2 (files, the loop on standard input, errors, the
exit status, `load`, `import`, `exit`) beside Easy-ISLisp.  None of
these could give a correct program a wrong answer.

- A file that would not open -- named to `islisp`, `load` or `import`
  -- was reported as `Error: <STREAM-ERROR>` and no more.  It says
  `cannot open "name"` now.
- A form that could not be read said what was wrong but not where.  The
  report names the file and the line on which the form begins (`in
  prog.lsp, line 5`), blanks and both kinds of comment passed over; a
  parse error in what a program reads from a stream gives no place.
- `load` and `import` returned the last value of the file; Easy-ISLisp's
  return `t`, and so do ours.
- `(exit 'a)` ended with the status 0; it is a `<domain-error>`.

`tests/run-tests.sh` has a section for cases the oracle cannot judge,
our messages and extensions: `tests/cases/NAME.lsp` held to
`NAME.expected` (output, errors, exit status).
