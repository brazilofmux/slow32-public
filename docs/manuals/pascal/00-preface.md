# Preface {-}

p7 is a Pascal compiler for SLOW-32.  It takes ISO 7185 Pascal, from
which it has its name, and Turbo Pascal.  It is itself written in ISO
7185 Pascal and compiles itself: the compiler in the container
`slow32:p7` is a SLOW-32 program.  It writes SLOW-32 assembly, which is
assembled and linked with p7's run-time library into an executable
that runs on any SLOW-32 engine.  In the container the whole of that is
one command, `s32p7`.

This manual describes the languages p7 accepts and what its programs
do.  It is written for someone who already knows Pascal, from the
standard, from Turbo Pascal or from Free Pascal, and it is not a
tutorial.

p7 has a sibling, PASC370, which compiles Pascal for MVS 3.8j.  The two
share one front end, and so one language; they differ in their code
generators, their run-time libraries, and what their machines make of
characters, reals and files.  What this manual says of the language
itself holds for PASC370 too, which has a manual of its own.

The tree has a second Pascal compiler, Free Pascal, in the container
`slow32:pascal`.  It is a larger language and a larger compiler.  This
manual is not about it, but it names it where p7 is measured against
it.

## The definitions {-}

Three definitions of Pascal matter here, and this manual names them
throughout:

ISO 7185
:   ISO 7185:1990, *Information technology -- Programming languages --
    Pascal*, at level 1, which adds conformant array parameters to
    level 0.  It is the language p7 compiles unless told otherwise, and
    where the standard speaks, it decides.

The era's extensions
:   What the Pascals of MVS shops had around 1980, Pascal/VS and
    Stanford Pascal: `otherwise` in a `case`, routines compiled
    separately, files opened by name, `halt`.  p7 takes them after a
    comment `{$E+}`, and they change nothing a standard program means.

Turbo Pascal
:   Borland's Turbo Pascal 5.5, with the additions of Borland Pascal 7
    that its programs use most.  p7 takes it under `--tp`, and what its
    programs print is held to what Turbo Pascal 5.5's print.

ISO 7185 and Turbo Pascal are two languages here, as they were two
compilers.  In the first, `string` and `unit` are names like any other
and an `integer` has 32 bits; in the second, they are Turbo's words and
an `integer` has 16.  Chapters 3 to 9 describe ISO Pascal, and chapters
11 to 14 say how Turbo Pascal differs from it.

## How this manual is checked {-}

Every example in this manual marked as a program is compiled, linked
and run each time the manual is checked (`python3 -I scripts/manual.py
check pascal`), and must write exactly the output shown.  With
`--engines` each also runs on every SLOW-32 engine, and must do the
same on each.  An example said to be refused is checked to be refused,
with the message quoted.

## Citations {-}

Sections of the standard are cited as ISO 6.8.3.9, which is the `for`
statement.  Neither it nor Borland's books are quoted at length here.
