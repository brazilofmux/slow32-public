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

Added on the user's word the same day: a program's own arguments.
`islisp file ... -- argument ...` gives the words after `--` to
`(line-argument)`, a vector of strings, and `(line-argument n)`, the
nth or nil -- Easy-ISLisp's function.  `tests/cases/args`.

### 9. [RESOLVED 2026-12-18] Source text: the manual's chapter 3

Probed for chapter 3 (§6-8, §18.1, §24: lexemes, comments, the written
form of each object, reserved names) beside Easy-ISLisp.  One could
give a correct program a wrong answer, the first.

- A token with an escape in it, by bars or `\`, was still tried as a
  number, so `|123|` and `\1` read as the integer 123 and 1, not as
  symbols (§18.1.1).  The token reader worked out whether a token had
  an escape and the caller set the answer to 0.  Its unused twin, which
  folded and then did not, is gone.
- A `\` in a string before a character other than `"` and `\` was
  dropped, so `"a\nb"` was three characters.  The text has only those
  two escapes (§24), so such a string is outside it; Easy-ISLisp keeps
  the backslash, and so do we now.
- `||`, the symbol with no name, was a parse error; a `|` never closed
  in a token that held an escape said nothing.
- `|.|` printed as `.`, which reads as the dot of a pair, and a symbol
  from `gensym` printed as an ordinary one of the same name.  Names of
  points alone print in bars; a gensym prints `#:G1`.
- `''a` printed `'A` but `` `a `` and `#'f` in the long form.  All are
  in the long form now, as Easy-ISLisp prints them.

`tests/cases/reader`.  Easy-ISLisp ends a `#|` comment at the first
`|#` (the text lets them nest, §6.2), folds `|foo|` to capitals
(§18.1.2 says not), and calls the backquote's form `quasi-quote`; the
manual says so where its examples differ.

### 10. [RESOLVED 2026-12-18] Classes, scope and extent: the manual's chapter 4

Probed for chapter 4 (§10-11: the class graph, metaclasses, `create`,
multiple inheritance, the six namespaces, shadowing, constants,
closures, dynamic extent) beside Easy-ISLisp.  One could give a correct
program a wrong answer.

- `(class-of (class <standard-object>))` was `<built-in-class>`, and
  `create` refused it; §10 makes it an instance of `<standard-class>`.
  It is one now.  The error classes stay built-in (every standard class
  is under `<standard-object>`, and they are not), and `create` still
  makes them, as §29.2's example does -- the text's own knot, which the
  manual names.
- A program's class printed in small letters without its brackets,
  `<class point>`, the shape of the predefined classes'.  It prints its
  name as written, `<class POINT>`, as Easy-ISLisp's does.

`tests/cases/classes`; three verify checks that hold `<standard-object>`
built-in are excepted (`tests/verify-exceptions.txt`, `docs/oracle.md`).
Easy-ISLisp mixes the function and class namespaces, refuses
`defclass` inside another form, and refuses a `setq` of a local binding
of a constant's name; the manual says so where its examples differ.

### 11. [RESOLVED 2026-12-18] Forms and functions: the manual's chapter 5

Probed for chapter 5 (§12: forms, the order of evaluation, lambda
lists, `function`, `funcall`, `apply`, `flet`, `labels`, the defining
forms) beside Easy-ISLisp.  None of these could give a correct program
a wrong answer.

- A name given twice in one `let`, `flet`, `labels` or `tagbody` was
  taken, the last one winning; the text allows each once (§12.7,
  §14.2, §14.7.1).  Each is a `<program-error>` now.  `let*` may still
  bind a name again.
- A `defun` or `defmacro` inside a `let` made a function that could not
  see the `let`'s variables (an `<unbound-variable>` when it ran).  It
  sees them, as Easy-ISLisp's does.

A defining form anywhere but toplevel is a violation in the text
(§12.4), and the change that refused one was tried and taken back:
Easy-ISLisp's own suite defines inside its `$test` forms throughout
(80 checks failed), and Easy-ISLisp refuses only `defconstant` there.
The manual says a program meant for another ISLISP should keep them at
toplevel.  Defining a function, variable or constant again is allowed,
as in Easy-ISLisp, whose suite redefines a constant.  `tests/cases/forms`.

### 12. [RESOLVED 2026-12-18] Predicates, variables and control: the manual's chapter 6

Probed for chapter 6 (§13-14) beside Easy-ISLisp, and every worked
example of the two sections run (117 of them; three are fragments in
the text): each gives the text's answer.  None of what follows could
give a correct program a wrong answer.

- `tagbody` took an integer as a tag, and `go` went to it; a tag is an
  identifier (§14.7.1).  A number is passed over now, as a literal is,
  and `go` to anything but a symbol is a `<program-error>`.  Refusing
  literals in the body altogether, as the text would, fails two checks
  of Easy-ISLisp's suite, which expects `(tagbody 1)` to be `nil`.

Choices the chapter records: `eq` is `eql` on numbers and characters;
there is no negative zero (`mk_float`); literals can be changed, a
`defconstant`'s value cannot.  Easy-ISLisp differs on `setf`'s order
(it evaluates the value before the place's subforms; §14.2 says the
place first), on `case` with strings (it compares them as `equal`),
and on an exit from a cleanup form to the exit's own destination,
which it refuses and the text permits.  `tests/cases/control`.

### 13. [RESOLVED 2026-12-18] Objects: the manual's chapter 7

Probed for chapter 7 (§15: defclass and its options, inheritance, the
class precedence list, defgeneric, defmethod, dispatch, both method
combinations, call-next-method, create, initialize-object) beside
Easy-ISLisp.  One could give a correct program a wrong answer.

- A slot's `:initform` was evaluated in the global environment, not in
  the `defclass`'s (§15.1).  A `defclass` inside a `let` or `flet`
  had an `<unbound-variable>`, or -- where a global of the same name
  existed -- that global's value, a wrong answer.  The initform is
  kept as a closure over the `defclass`'s environment now.
- `defgeneric` took an option twice, the last winning, and
  `(:method-combination)` with no name as `nil`; each option is once,
  with one argument (§15.2.1).

Easy-ISLisp is wrong in five places the manual names: it evaluates an
`:initform` though the initarg was given, and in the `defclass`'s
dynamic bindings; its `:boundp` function says `t` of an unbound slot;
an inherited slot redefined in a subclass reads another slot; its
`:around` method's `call-next-method` returns the last `:after`
method's value.  It also takes no `<symbol>` specializer.
`tests/cases/initform`.

### 14. [RESOLVED 2026-12-18] Macros and coercions: the manual's chapter 8

Probed for chapter 8 (§16-17: defmacro, the backquote, the, assure,
every cell of convert's table) beside Easy-ISLisp, and §16-17's worked
examples run: each gives the text's answer.  One defect could give a
correct program a wrong answer, the first.

- `,@` inside a backquoted vector was left as written:
  `` `#(1 ,@x) `` gave `#(1 (UNQUOTE-SPLICING X))`.  A vector's elements
  are expanded as a list's are now, splices included.
- `,@` of something not a proper list was taken: `,@2` vanished and
  `,@'(2 . 3)` lost the 3.  §16 asks for a list; it is a
  `<domain-error>` now.
- `(defmacro if ...)` replaced the special operator for the rest of
  the program; `defun` already refused that.  `defmacro` does too.
- `convert` from a string to a number did not take the radix forms
  `#x1F`, `#b101`, `#o17`, which `parse-number` takes and §17 makes
  the same.  Both use one reader of a number's lexeme now
  (`parse_number_lexeme`).

`tests/cases/macros`.  `islisp` expands a macro form each time it is
evaluated, not once while the program is prepared as the text has it;
the manual says what that allows.

### 15. [RESOLVED 2026-12-18] Symbols and characters: the manual's chapter 9

Probed for chapter 9 (§18 symbols, names, properties, gensym; §20
characters) beside Easy-ISLisp, and §18-20's worked examples run: each
gives the text's answer.  One defect could give a correct program a
wrong answer.

- Characters were bytes, and a string's characters its bytes: `(length
  "aλb")` was 4 and `(elt "aλb" 1)` half a λ.  §6 leaves the characters
  past ASCII to the implementation, but a string that holds one must
  count it once.  On the user's word (2026-12-18) the characters are
  Unicode's now: a character is a code point, 0 to #x10FFFF less the
  surrogates; a string holds UTF-8, its length and indexes counting
  characters, and a character set into it may change its length in
  bytes (`src/unicode.c`; the string keeps a cursor, so a loop over a
  string past ASCII walks it once).  Streams read and write UTF-8, a
  byte that begins no character read as Latin-1's; `~T` counts
  characters.  The reader folds letters past ASCII to upper case,
  Unicode's simple mapping, from the tables libutf's data gives the C
  runtime (`runtime/utf/wctype_tables.h`) -- the same on the host,
  under clang and under stage08 -- and the printer bars a name with a
  letter the reader would fold.

Easy-ISLisp reads `|foo|` as `FOO`, counts the name of §18.1.1's
example as twelve characters (the text says five), takes property
names that are not symbols, and reads neither `#\λ` nor `'λ`.
`tests/cases/unicode`.

### 16. [RESOLVED 2026-12-18] Numbers: the manual's chapter 10

Probed for chapter 10 (§19: comparison, arithmetic, the float and
integer functions) beside Easy-ISLisp, and §19's worked examples run:
each gives the text's answer, within the last digit the text allows
the transcendental functions.  Three defects could give a correct
program a wrong answer, all where an integer meets a float.

- An integer was compared with a float by converting it, rounding it:
  `(= 100000000000000000001 1e20)` was `t`, and so was `(= (+ (expt 2
  53) 1) (float (+ (expt 2 53) 1)))`.  §19.1 compares mathematical
  values.  Now the float's integral part is made an integer, compared
  exactly, and then its fraction.
- An integer of three limbs or more became a float a limb at a time,
  rounding at each step: `(float (+ (expt 2 95) (expt 2 42) 1))` came
  out an ulp low.  Now its top 64 bits, with a sticky bit for the rest,
  are rounded once.  A quotient of integers that do not divide was the
  quotient of their two floats, rounded three times; it is the integer
  quotient of the dividend scaled to 66 bits, with the remainder as a
  sticky bit, rounded once.  The square root of an integer that is no
  square is rounded once the same way.
- An integer past the floats became an infinity: `(float (expt 10
  400))` was `+Inf`, `(log (expt 10 400))` `+Inf`, and a quotient of
  two such integers `NaN`.  Now a coercion to float of an integer too
  large is a `<floating-point-overflow>` (§19's coercions are as if by
  `float`), and `log`, `sqrt` and `quotient`, whose answers are floats
  when the arguments are not, work from the integers themselves:
  `(log (expt 10 400))` is 921.03..., `(sqrt (+ (expt 10 400) 1))`
  1.0e200.

Easy-ISLisp prints floats to six digits, gives `(quotient (expt 10 30)
7)` as an integer (the text: a float unless the divisor divides),
takes floats in `gcd` and `isqrt`, signals no domain error for `(log
0)` or `(atanh 1)`, and refuses `(atan2 0 0)`, which the text leaves
to the implementation (`islisp`: 0.0).  `tests/cases/numbers`.

### 17. [RESOLVED 2026-12-18] Lists: the manual's chapter 11

Probed for chapter 11 (§21: conses, `nil`, the list functions)
beside Easy-ISLisp, and §21's worked examples run: each gives the
text's answer.  No defect gave a correct program a wrong answer; two
stopped one that should have gone on.

- A circular list hung every function that walks a list: `length`,
  `reverse`, `append`, the mapping functions.  `list_length` walks a
  second pointer at half speed now, and a list that meets itself is no
  proper list: a `<domain-error>`, as a dotted one is.  (`listp` of a
  circular list is `t`, as §21.3's example has it.)
- Running out of storage was a fatal exit when the collector's object
  set could not grow (`out of memory (object set)`), and when a cons
  could not be had the `<storage-exhausted>` it signalled needed
  storage too: it ran out again, collected, signalled again, until the
  stack overflowed.  Room in the set is made before an object is
  allocated now, and 256 KB is held back to be freed when storage runs
  out, so the condition and its handler have some; a collection that
  finds room takes it back.  `(create-list 5000000)` in the 32 MB heap
  is a `<storage-exhausted>` a handler takes, twice over.

A dotted list given where a list is wanted was a `<program-error>` in
`reverse`, `append`, `member`, `assoc` and the mapping functions and a
`<domain-error>` in `length`; it is a `<domain-error>` in all of them
now, §21.3's error-id for an argument that is no list.  `apply`'s last
argument keeps the `<program-error>` Easy-ISLisp's suite expects.

Easy-ISLisp hangs on a circular list too, takes dotted lists in
`reverse`, `append`, `member` and `mapcar` (inventing a `nil` for the
dotted end), compares strings in `member` by more than `eql`, and
takes a `nil` in an association list.  `tests/cases/lists`.

### 18. [RESOLVED 2026-12-18] Arrays, vectors, strings, sequences: the manual's chapter 12

Probed for chapter 12 (§22 arrays, §23 vectors, §24 strings, §25 the
sequence functions) beside Easy-ISLisp, and their worked examples run:
each gives the text's answer.  No defect gave a correct program a
wrong answer; one refused what the text allows.

`(length '(a b . c))` was a `<domain-error>`; §25 says it is 2, the
conses at the top level.  `length`, `elt`, `subseq` and `map-into`
count a list's conses now (`list_conses` in `heap.c`), so they reach
the elements a dotted list has; a circular list is still a
`<domain-error>`.  The list functions of §21 still want a list that
ends in `nil` (ISSUES 17).

A start position equal to the string's length in `char-index` and
`string-index` stays an index out of range: the text does not say,
and Easy-ISLisp's suite checks for the error (`string.lsp`).

`subseq` of a list walks it once now (it walked from the front for
each element).  Easy-ISLisp prints an unfilled element as `<undef*>`,
takes `1.0` as an index in `aref` and an array in `elt`, takes a
non-character into a string through `map-into`, and stops with a
segmentation fault on `(set-elt 1 (create-string 2) 0)`.
`tests/cases/sequences`.

### 19. [RESOLVED 2026-12-18] Streams, input and output, files: the manual's chapter 13

Probed for chapter 13 (§26 streams, §27 input and output, `format`,
§28 files) beside Easy-ISLisp, and their worked examples run: each
gives the text's answer.  One defect could give a correct program a
wrong answer.

- `(open-input-file name 16)` was taken, and its `read-byte` gave
  bytes of 8 bits, as if 8 had been asked for; `write-byte` refused
  what 16 bits hold.  A byte is 8 bits now, the size §26.1 requires
  of every implementation, and any other size is a `<domain-error>`
  when the file is opened.

Four more where `islisp` and the text disagreed:

- An object the end of a stream cut short, `(read s nil 'eof)` of
  `"(1 2"`, was a `<parse-error>`; §29's `end-of-stream` names this
  case, and `read` signals `<end-of-stream>` now, whatever its
  eos-error-p (the object was begun).  Reading a program's text keeps
  the `<parse-error>` that names the file and line.
- `(class <character>)`, the element class §26.1 names as the
  default, was a `<domain-error>` when given; `open-input-file` and the
  rest take it, and `file-length` counts characters in it.
- `file-position` and `set-file-position` of a string stream gave a
  position; §28 says a stream that is not to or from a file is a
  `<domain-error>`.
- `finish-output` of an input stream returned `nil`; §26.1 says a
  `<domain-error>`.

`file-length` in units that are not a multiple of 8 bits stays a
`<domain-error>`, as Easy-ISLisp's suite checks.  Easy-ISLisp writes
the characters of `~S` of a string or a character with their
backslashes doubled, leaves a stream open when a `throw` leaves
`with-open-output-file`, writes text into a binary stream, takes
`finish-output` of an input stream, gives -1 for the position of a
string stream, and stops with a segmentation fault on
`get-output-stream-string` of the standard output.
`tests/cases/streams`.

### 20. [RESOLVED 2026-12-19] Conditions and errors: the manual's chapter 14

Probed for chapter 14 (§9 errors, §29 the condition system) beside
Easy-ISLisp.  One defect could give a correct program a wrong answer:

- `condition-continuable` of a condition signalled with
  `(signal-condition c t)` gave `t`.  §29.2.1 says `t` asks for a
  description of the implementation's own, a string; it is
  "Continue with no special action." now.

One standard function was missing:

- `report-condition`, the generic function of §29.2.2, was not
  defined.  It is now, with a method for every condition that writes
  what the condition's data say (`bad THING` for
  `(error "bad ~A" 'thing)`), and a program may add methods.  The
  report of an error no handler takes is written through it.

And the reports of errors no handler takes said too little:

- A `<program-error>` or `<control-error>` named only its class.
  Each now says why -- `CAR takes 1 argument, not 2`, `index 5 is out
  of range for "abc"`, `malformed form (IF)`, `throw to NOCATCH, for
  which no catch waits` -- from two slots of `<error>` that only
  `islisp` fills.
- A `<domain-error>` for a value of the right class but out of range,
  `(write-byte 256 s)`, said 256 was not an integer; it says it is
  one, but not one the operation takes.  Classes are named as
  `<CONS>`, not `<class cons>`.
- Calling a generic function no method of which applies was an
  `<undefined-function>` naming a function that was defined; it is a
  `<program-error>` saying no method applies.
- The report names the file and line where the top-level form being
  evaluated began.

`(defclass c (<error>) ...)` stays refused: §10 lets the condition
classes be built-in, as they are here, and a built-in class is no
superclass of a defined one; Easy-ISLisp refuses it too.
`(create (class <storage-exhausted>))` stays a `<program-error>`, as
Easy-ISLisp's suite checks.  Easy-ISLisp has no `report-condition`
(a call stops it with a segmentation fault), formats no
`continue-string`, signals a `<domain-error>` for a call with the
wrong number of arguments, and stops, without a handler, on a
`return-from` or `throw` with nowhere to go.  `tests/cases/conditions`.

### 21. [RESOLVED 2026-12-19] Time, identity, the extensions: the manual's chapter 15

Probed for chapter 15 (§30, and what `islisp` adds) beside
Easy-ISLisp.  Every function, special operator and macro the standard
defines is present.  Two defects could give a correct program a wrong
answer:

- `get-universal-time` and `get-internal-real-time` cut the host's
  64-bit seconds to a 32-bit `long`, which on SLOW-32 is wrong from
  January 2038.  They are built from the 64-bit value now.
- `get-internal-run-time` read `clock()`, 32 bits of microseconds on
  SLOW-32, cast to a signed `long`: after about 36 minutes of
  processor time it went negative, and the difference of two calls
  was wrong.  It reads the process clock's 64-bit seconds now.

And two in `sleep`, Easy-ISLisp's extension:

- `(sleep 0.5)` did not sleep: the seconds were cut to a whole number.
  It sleeps the fraction now (`nanosleep`).
- `(sleep -1)` turned -1 into an unsigned count and slept for about
  136 years.  A negative time is a `<domain-error>` now.

`get-internal-real-time` counts on the monotonic clock now, which no
one sets, so the difference of two calls is the time between them.
`sleep` gives `t`, as Easy-ISLisp's does.  `system` gives the
command's exit status where there is a shell (it gave the wait status,
768 for `exit 3`); on SLOW-32 there is none and it gives -1.
Easy-ISLisp's `eval` sees the lexical variables around it; `islisp`'s
evaluates in the global environment, where §12's forms have no access
to a caller's.  `tests/cases/misc`.

### 22. [RESOLVED 2026-12-19] The limits: the manual's appendix A

Measured for appendix A on SLOW-32.  One defect could give a correct
program a wrong answer:

- A list of more than 100000 elements was written with a dot after
  the 100000th, `(0 0 ... 0 . (0 0))`: a cut meant to stop a circular
  list from being written for ever.  The cut is made only for a
  circular list now, which `list_conses` finds, and ends with ` ...`;
  before, it wrote the circle again after the dot, until the heap was
  full.  A list nested more than 10000 deep was written with `...` in
  its innermost place; it is written whole now, or the stack is full.

And the limits a program reached were not errors it could handle:

- A recursion of some 26000 calls, or data nested some 130000 deep
  given to `equal`, ran the 4 MB C stack out and stopped `islisp` with
  a memory fault.  Every C function that recurses on a program's forms
  or data (`eval`, `equal`, the printer, the reader, quasiquote,
  `setf`) checks the stack, and past 3.5 MB (7 on a 64-bit host)
  signals a `<storage-exhausted>`; the rest is lent to the handler.
  The check at 100000 nested `eval`s, never reached, is gone.
- The root stack (a call's arguments, `apply` of a list of 250000)
  and the dynamic-binding stack, when full, ended `islisp` past any
  handler; each signals a `<storage-exhausted>` now, with a reserve
  for the handler.  Full again before the program is well below the
  limit, `islisp` stops.
- A `<storage-exhausted>` says which store is full: the reason slots
  of ISSUES 20 are on `<serious-condition>` now.
- `(import name)` with a name too long for its 1024-byte path cut the
  name and loaded whatever file the cut named; it is a
  `<stream-error>` now.

`tests/cases/limits`.

### 23. [RESOLVED 2026-12-19] What the standard leaves to islisp: appendix B

Probed for appendix B: each answer the standard leaves to the
implementation, beside Easy-ISLisp.  No defect could give a correct
program a wrong answer.  One report said too little: a closed stream
read or written was `Error: <STREAM-ERROR>` and nothing more; it says
`#<stream> is closed` now.  `tests/cases/conditions`.

### 24. [RESOLVED 2026-12-20] The limits' checks cost a quarter of the time

22's checks for a full store were on the hottest paths: every eval,
every gc_push and every equal compared the C stack's depth with a
limit read from memory, then checked again whether a lent reserve could
be taken back.  clang made gc_push a function with a frame for the
error path it had inlined.  tests/lists.lsp went from 3.92 to 4.84
billion instructions; the builder's arm64 round timed out on it under
the reference interpreter.

Now each check is one compare with a limit worked out once
(stack_floor, root_limit, dyn_limit), the error paths are out of line
and noreturn (fatal, isl_error, err_why, nlx_throw and the three
store-full routines), and the reserves come back where a handler is
left: nlx_throw, through which every way out of one goes, top level
included (limits_recover).  lists.lsp: 3.90 billion.  The same change
made gc_push frameless.

The noreturn on nlx_throw showed SLOW-32's <setjmp.h> declaring
longjmp without it, which C11 7.13.2.1 has; the kit's <stdlib.h> had it
on none of exit, abort and _Exit either.  Both libraries' headers say so
now; the runtime's archives come out the same.

And the stage08 build had not built since 0ad7c615 (12-19), whose
system() decodes a wait status with <sys/wait.h>, a header the kit's
library has not: SLOW-32 runs no commands, and its system() returns -1
in both libraries.  builtin.c takes the header and the decoding only
off SLOW-32 now.  tests/run-tests.sh had thrown the failed build away
and compared the stage08 binary left from before it: a failed build is
a failure now, and leaves no binary behind.
