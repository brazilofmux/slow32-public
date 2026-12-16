#!/bin/bash
# fortran/ test harness.
#
# Gate 1 (backend-slice): drives the COPIED SLOW-32 backend with
# hand-built HIR and no Fortran frontend, then runs the result on the
# emulator.  This is the load-bearing test for the copy: if a re-sync
# from selfhost/ breaks the frontend contract in f77_contract.h, this
# fails immediately and specifically, rather than surfacing later as a
# mysterious miscompile in Fortran code.
set -u

HERE="$(cd "$(dirname "$0")" && pwd)"
FDIR="$(cd "$HERE/.." && pwd)"
ROOT="$(cd "$FDIR/.." && pwd)"
LLVM_BIN="${LLVM_BIN:-$HOME/llvm-project/build/bin}"
# Tree paths by default; the S32_* knobs compile.sh honours point the suite
# at an installed copy (the slow32:fortran image: /opt/slow32).
AS="${S32_AS:-$ROOT/tools/assembler/slow32asm}"
LD="${S32_LD:-$ROOT/tools/linker/s32-ld}"
RT="${S32_RT:-$ROOT/runtime}"
HOSTCC="${HOSTCC:-gcc}"
EMU="${EMU:-$ROOT/tools/emulator/slow32}"
SKIPPED=""

W="$(mktemp -d /tmp/f77-tests.XXXXXX)"
# The oracle runs on a COPY in a $HOME-based scratch dir: podman's
# macOS VM does not share /tmp, and a test that OPENs files must never
# scribble them into tests/f77/ (the mounted directory).
OW="$(mktemp -d "$HOME/.f77-oracle.XXXXXX")"
trap 'rm -rf "$W" "$OW"' EXIT

PASS=0; FAIL=0

report() {
    if [ "$2" = "0" ]; then printf "  %-24s PASS\n" "$1:"; PASS=$((PASS+1))
    else printf "  %-24s FAIL%s\n" "$1:" "${3:+ ($3)}"; FAIL=$((FAIL+1)); fi
}

# --- Gate 1: backend slice -------------------------------------------
# Gates 1 and 2 build host programs, and gate 1 also needs clang for its
# driver.  Without them (the slow32:fortran image has neither) they are
# SKIPPED by name, and the summary says so.
if ! command -v "$HOSTCC" >/dev/null 2>&1 || [ ! -x "$LLVM_BIN/clang" ]; then
    printf "  %-24s SKIP (no host C compiler / clang)\n" "backend-slice:"
    SKIPPED="$SKIPPED backend-slice"
elif ! "$HOSTCC" -I"$FDIR/src" -O1 -w -o "$W/slice" "$HERE/backend_slice.c" 2>"$W/cc.log"; then
    report "backend-slice" 1 "host build"
else
    "$W/slice" "$W/slice.s" 2>/dev/null
    "$AS" "$W/slice.s" "$W/slice.s32o" >/dev/null 2>&1
    "$LLVM_BIN/clang" -target slow32-unknown-none -S -emit-llvm -O1 \
        -I"$RT/include" "$HERE/backend_slice_drv.c" -o "$W/drv.ll" 2>/dev/null
    "$LLVM_BIN/llc" -mtriple=slow32-unknown-none "$W/drv.ll" -o "$W/drv.s" 2>/dev/null
    "$AS" "$W/drv.s" "$W/drv.s32o" >/dev/null 2>&1
    "$LD" -o "$W/slice.s32x" "$RT/crt0.s32o" "$W/drv.s32o" "$W/slice.s32o" \
        "$RT/libm.s32a" "$RT/libc_debug.s32a" "$RT/libs32.s32a" >/dev/null 2>&1
    "$EMU" "$W/slice.s32x" 2>/dev/null \
        | grep -vE "^Starting execution|^HALT at|^$|^Program halted|^Instructions|^Cycles|^Wall|^Performance|^MMIO" \
        > "$W/slice.out"
    if diff -q "$W/slice.out" "$HERE/backend_slice.expected" >/dev/null 2>&1; then
        report "backend-slice" 0
    else
        report "backend-slice" 1 "output mismatch"
        diff "$HERE/backend_slice.expected" "$W/slice.out" | head -10
    fi
fi

# --- Gate 2: card image + tokenizer ----------------------------------
if ! command -v "$HOSTCC" >/dev/null 2>&1; then
    printf "  %-24s SKIP (no host C compiler)\n" "lex-torture:"
    SKIPPED="$SKIPPED lex-torture"
elif ! "$HOSTCC" -I"$FDIR/src" -O1 -w -o "$W/lexdump" "$HERE/lexdump.c" 2>"$W/lex.log"; then
    report "lex-torture" 1 "host build"
else
    "$W/lexdump" "$HERE/torture.f" > "$W/torture.out" 2>&1
    if diff -q "$W/torture.out" "$HERE/torture.expected" >/dev/null 2>&1; then
        report "lex-torture" 0
    else
        report "lex-torture" 1 "token stream mismatch"
        diff "$HERE/torture.expected" "$W/torture.out" | head -12
    fi
fi

# --- Gate 3: differential vs the gfortran oracle ----------------------
# Each tests/f77/*.f is run under gfortran-in-a-container (expected) and,
# once fortran/out/f77 exists, under our compiler on the emulator
# (actual).  stdout and exit status must both match.  gfortran sends the
# `STOP n` message to stderr and the code to the exit status, so stdout
# stays clean for diffing.
F77="${S32_F77:-$FDIR/out/f77}"
LIBF77="${S32_LIBF77:-$FDIR/runtime/libf77.s32o}"
# Without the oracle (no podman, or no slow32:fortran-oracle image -- the
# case inside the slow32:fortran image) the programs still run: each is
# self-checking and ends in STOP 0, so "compiles, runs, exits 0" is a real
# gate, just not the differential.  Reported as such, never as the full one.
ORACLE=1
if ! "$HERE/oracle.sh" --check >/dev/null 2>&1 && \
   ! podman image exists slow32:fortran-oracle 2>/dev/null; then
    ORACLE=0
fi
if [ ! -x "$F77" ]; then
    printf "  %-24s SKIP (no compiler yet -- milestone 3)\n" "differential:"
else
    if [ "$ORACLE" = 0 ]; then
        printf "  %-24s SELF-CHECK ONLY (oracle image absent: exit 0 required, output not diffed)\n" "differential:"
        SKIPPED="$SKIPPED oracle-diff"
    fi
    for f in "$HERE"/f77/*.f "$HERE"/f77/*.F "$HERE"/f77/*.f90 "$HERE"/f77/*.F90; do
        [ -e "$f" ] || continue
        b="$(basename "$f")"; x="${b##*.}"; b="${b%.*}"
        # A sibling <name>.in is the program's stdin (for READ tests),
        # fed identically to the oracle and to the emulator.  /dev/null
        # otherwise, so a runaway READ cannot hang on the terminal.
        IN="/dev/null"
        [ -f "$HERE/f77/$b.in" ] && IN="$HERE/f77/$b.in"
        # A sibling <name>.expected pins the program to that output instead
        # of gfortran's, where slow-32 differs from gfortran on purpose; the
        # .f says why.  It must end in STOP 0 like any other.
        PINNED=0
        if [ -f "$HERE/f77/$b.expected" ]; then
            PINNED=1
            cp "$HERE/f77/$b.expected" "$W/$b.want"; wrc=0
        elif [ "$ORACLE" = 1 ]; then
            cp "$f" "$OW/$b.$x"
            "$HERE/oracle.sh" "$OW/$b.$x" < "$IN" > "$W/$b.want" 2>/dev/null; wrc=$?
        fi
        # our compiler -> .s -> .s32o -> .s32x -> emulator, by compile.sh,
        # the driver the image ships as s32f77 (its link line is the one a
        # user gets: --mmio, which carries STOP n out as the exit status,
        # and its heap).  From $W: a module's .mod lands there.
        if ! (cd "$W" && S32_F77="$F77" S32_LIBF77="$LIBF77" S32_AS="$AS" S32_LD="$LD" S32_RT="$RT" \
                  "$FDIR/compile.sh" "$f" -o "$W/$b.s32x") >"$W/$b.cc.log" 2>&1; then
            report "diff:$b" 1 "$(grep -v '^ ' "$W/$b.cc.log" | head -1)"; continue
        fi
        # cwd inside $W so files a test OPENs land in scratch space.
        (cd "$W" && "$EMU" "$W/$b.s32x" < "$IN" 2>/dev/null) \
            | grep -vE "^Starting execution|^HALT at|^$|^Program halted|^Instructions|^Cycles|^Wall|^Performance|^MMIO|^Exit code" \
            > "$W/$b.got"
        (cd "$W" && "$EMU" "$W/$b.s32x" < "$IN" >/dev/null 2>&1); grc=$?
        # Agreement is necessary but NOT sufficient.  Every program in
        # f77/ is self-checking and ends in STOP 0, so a non-zero exit
        # means an assertion tripped -- and if the oracle trips the same
        # one, a plain diff calls that a PASS while the test has in fact
        # stopped early and never exercised what it was written for.
        # That happened: slice6 asserted FLAT(2)==21 against a fill of
        # I+10*J, stopped at its second check on BOTH compilers, and
        # reported PASS for several commits.  So require exit 0 too.
        if [ "$PINNED" = 1 ]; then
            if ! diff -q "$W/$b.want" "$W/$b.got" >/dev/null 2>&1 || [ "$grc" != "0" ]; then
                report "pin:$b" 1 "output differs from $b.expected, or STOP $grc"
                diff "$W/$b.want" "$W/$b.got" | head -8
            else
                report "pin:$b" 0
            fi
        elif [ "$ORACLE" = 0 ]; then
            if [ "$grc" = "0" ]; then report "self:$b" 0; else report "self:$b" 1 "STOP $grc -- an assertion tripped"; fi
        elif ! diff -q "$W/$b.want" "$W/$b.got" >/dev/null 2>&1 || [ "$wrc" != "$grc" ]; then
            report "diff:$b" 1 "output/exit differs (ours=$grc oracle=$wrc)"
            diff "$W/$b.want" "$W/$b.got" | head -8
        elif [ "$grc" != "0" ]; then
            report "diff:$b" 1 "both stopped early at STOP $grc -- test never completed"
        else
            report "diff:$b" 0
        fi
    done
fi

# --- Gate: programs of several files ------------------------------------
# tests/multi/<name>/ holds the files of one program, compiled one at a
# time and linked by compile.sh, and <name>/expected what gfortran prints for them
# (recorded with gfortran on all the files at once).  The differential
# gate above builds every program from one file, so it never saw what
# only crosses files: COMMON blocks were a local label per file, two
# files naming /INFOC/ had two blocks (found by LAPACK's testing XERBLA),
# and a module reaches another file only through its .mod.
if [ -x "$F77" ]; then
    for d in "$HERE"/multi/*/; do
        [ -d "$d" ] || continue
        b="$(basename "$d")"
        mw="$W/multi-$b"
        mkdir -p "$mw"
        srcs=()
        for f in "$d"*.f "$d"*.f90; do [ -e "$f" ] && srcs+=("$f"); done
        # compile.sh is the driver the image ships as s32f77: the modules'
        # .mod files land in $mw, the directory it runs in
        if ! (cd "$mw" && S32_F77="$F77" S32_LIBF77="$LIBF77" S32_AS="$AS" S32_LD="$LD" S32_RT="$RT" \
                  "$FDIR/compile.sh" "${srcs[@]}" -o "$mw/p.s32x") > "$mw/cc.log" 2>&1; then
            report "multi:$b" 1 "$(grep -v '^ ' "$mw/cc.log" | head -1)"; continue
        fi
        (cd "$mw" && "$EMU" "$mw/p.s32x" < /dev/null 2>/dev/null) \
            | grep -vE "^Starting execution|^HALT at|^$|^Program halted|^Instructions|^Cycles|^Wall|^Performance|^MMIO|^Exit code" \
            > "$mw/got"
        if diff -q "$d/expected" "$mw/got" > /dev/null 2>&1; then report "multi:$b" 0
        else report "multi:$b" 1 "output differs from expected"; diff "$d/expected" "$mw/got" | head -6; fi
    done
fi

# --- Gate: program units the compiler must refuse ----------------------
# How the compiler divides a source into units is where a mistake loses
# a unit without a word.  A PROGRAM statement inside a subprogram (its
# END missing), a second main program, a label referred to but never
# defined, and text a statement leaves unread (DIMENSION A(3) B(2):
# the guard that would have caught INTEGER N/9000/ being skipped) are
# refused, each with its message; f77/mainlast.f has a main program after its subprograms.
# The message names the statement's own line even when the statement
# called a subprogram whose text was read in its place (callline).
# Found by fort370 (reported on H390-MVS), whose unit scan is this one's.
# A COMPLEX*16 FUNCTION referenced where its name is implicitly REAL is
# the mismatch it is (lenfn); COMPLEX*16 itself was refused until
# 2026-11-08.  Other lengths are read as fort370 reads them.
# END DO (MIL-STD-1753, from fort370): a DO left waiting for its END
# DO, an IF block without END IF, and an END DO with no DO open.  A
# labelled DO that its label never closes -- no such statement (nodo),
# or the label inside another DO's range (crossdo) -- compiled silently.
# Two subprograms of one name, a FUNCTION and a SUBROUTINE of one name,
# and an ENTRY with a subprogram's name compiled silently too, and a
# CALL reached whichever came first (from fort370).
# A function whose type in its caller differs from its definition's --
# implicitly REAL there, INTEGER FUNCTION here (fntype), or INTEGER
# against LOGICAL (fnlog) -- compiled silently; gfortran refuses both.
# A format the compiler can see, a FORMAT statement or a character
# constant, is checked (from fort370): an nH running past the end
# (fmth), a count with no descriptor (fmtcnt), a missing width (fmtwid),
# a letter that is no descriptor (fmtlet), unpaired parentheses (fmtpar),
# a constant format (fmtcon), an Iw.m with m past w (fmtiwm: I10.20 printed
# asterisks).  The runtime used to read each some other way.  A list after
# PRINT f or READ f needs its comma (prcomma, rdcomma): blanks do not count,
# so PRINT * 1234 was PRINT*1234 and printed 1234 (from fort370, MV410).
# The reductions (Fortran 90) of an array expression: DIM= that would give
# an array in a scalar's place, an argument that is no array or of the
# wrong type, a keyword the intrinsic does not take, a DIM outside the rank.
# Assumed-shape dummies (Fortran 90; as*): an explicit interface, an array
# actual of the dummy's rank, and only for a dummy; an assumed-size
# actual is refused.
# A whole CHARACTER array was its first element wherever it was not an
# actual argument or I/O's: D = C assigned C(1) to D(1) and stopped
# (charwhole; CHARACTER array assignment since, a scalar's place still
# refused).  TRIM's argument is a scalar (it was trimmed elementwise);
# a constructor's values have one length; the shapes in an array
# expression conform where gfortran can tell they do not (shp*: N =
# N(1:2) compiled, reading past the section).  Array-valued functions
# (afn*): not in a scalar's place, with an explicit interface, of a known
# CHARACTER length, without ENTRY, not through a generic yet.
# The array-valued intrinsics' limits: a SHAPE of no constant size and an
# ORDER of the wrong size, MATMUL's and TRANSPOSE's ranks, SPREAD's DIM,
# MERGE's sources of two types, an array SHIFT of the wrong rank or
# shape, a BOUNDARY of another length; a constructor flattening its
# arrays to a count the target's shape does not have (aconshp).
# WHERE (Fortran 90): one inside another and the masked ELSEWHERE are
# Fortran 95's; its body is array assignments; its mask is a LOGICAL array
# of the assignments' rank (where*).
# Construct names (Fortran 90; cn*): each names one construct and no
# variable; END DO and END IF carry the construct's name or none, as it
# has one or not, ELSE and ELSE IF the construct's or none; EXIT and CYCLE name a DO around them (EXIT
# from an IF is Fortran 2008's).  Two ELSEs, ELSE IF after ELSE, and text
# after END IF were taken silently before (else2, elseelif, endifjunk).
# SELECT CASE (Fortran 90; sel*): no value in two CASEs, values constants
# of the selector's type, one CASE DEFAULT, only CASEs right after the
# SELECT, no LOGICAL range, the construct name on END SELECT, an INTEGER,
# LOGICAL or CHARACTER selector; EXIT from it is Fortran 2008's.
if [ -x "$F77" ]; then
    printf '      SUBROUTINE PRINTIT\n      RETURN\n      PROGRAM HELLO\n      CALL PRINTIT\n      END\n' > "$W/noend.f"
    printf '      PROGRAM A\n      END\n      PROGRAM B\n      END\n' > "$W/twomain.f"
    printf '      GO TO 99\n      END\n' > "$W/nolabel.f"
    printf '      DIMENSION A(3) B(2)\n      END\n' > "$W/nocomma.f"
    printf '      X = 1.0\n      CALL FOO(X) Z\n      END\n      SUBROUTINE FOO(Y)\n      Y = 2.0\n      END\n' > "$W/callline.f"
    printf '      X = G(1.0)\n      END\n      COMPLEX*16 FUNCTION G(Y)\n      G = Y\n      END\n' > "$W/lenfn.f"
    printf '      K = KF(3)\n      END\n      INTEGER FUNCTION KF(N)\n      KF = N * KF(N - 1)\n      END\n' > "$W/recfn.f"
    printf '      INTEGER L(4), X\n      X = L\n      END\n' > "$W/wholearr.f"
    printf '      REAL, ALLOCATABLE :: A(:)\n      REAL B\n      EQUIVALENCE (A, B)\n      END\n' > "$W/alloceq.f"
    printf '      SUBROUTINE S(A)\n      REAL, ALLOCATABLE :: A(:)\n      END\n' > "$W/allocarg.f"
    printf '      REAL, ALLOCATABLE :: A(10)\n      END\n' > "$W/allocshape.f"
    printf '      INTEGER K(3)\n      K(1:3) = (/ 1, 2 /)\n      END\n' > "$W/aconshape.f"
    printf '#define N 3\n      X = N\n      END\n' > "$W/cppdef.F"
    printf '#if 1\n      X = 1\n      END\n' > "$W/cppopen.F"
    printf 'x = 1 & y = 2\nend\n' > "$W/freeamp.f90"
    printf "x = 1\nprint *, 'open\nend\n" > "$W/freestr.f90"
    printf 'real(16) :: q\nend\n' > "$W/kindq.f90"
    printf 'integer(8) :: i8\nend\n' > "$W/kindi8.f90"
    printf 'x = 1.0_k\nend\n' > "$W/kindlit.f90"
    printf 'y = 2.0_16\nend\n' > "$W/kindlit16.f90"
    printf 'program p\ninterface\nsubroutine s(x)\nx = 1.0\nend subroutine\nend interface\nend\n' > "$W/ibexec.f90"
    printf 'program p\ninterface\nreal function f(x)\nend function\nend interface\nreal :: f\nend\n' > "$W/ibredecl.f90"
    printf 'use nosuch\nend\n' > "$W/usenone.f90"
    printf 'use, intrinsic :: iso_fortran_env\nend\n' > "$W/useintr.f90"
    printf 'module mg\ninterface g\nmodule procedure a\nend interface\ncontains\nsubroutine a(x)\nreal x\nend subroutine a\nend module mg\nuse mg\ncall g(1)\nend\n' > "$W/genmiss.f90"
    printf 'a: do i=1,2\nend do a\na: do i=1,2\nend do a\nend\n' > "$W/cndup.f90"
    printf 'integer a\na=1\na: do i=1,2\nend do a\nend\n' > "$W/cnvar.f90"
    printf 'a: do i=1,2\nend do a\na=1\nend\n' > "$W/cnvar2.f90"
    printf 'a: do 10 i=1,2\n10 continue\nend\n' > "$W/cnlab.f90"
    printf 'do i=1,2\nend do a\nend\n' > "$W/cnendx.f90"
    printf 'a: do i=1,2\nend do\nend\n' > "$W/cnendnone.f90"
    printf 'a: if (.true.) then\nelse b\nend if a\nend\n' > "$W/cnelse.f90"
    printf 'a: if (.true.) then\nelse if (.false.) then b\nend if a\nend\n' > "$W/cnelif.f90"
    printf 'a: if (.true.) then\nexit a\nend if a\nend\n' > "$W/cnexitif.f90"
    printf 'do i=1,2\na: if (.true.) then\ncycle a\nend if a\nend do\nend\n' > "$W/cncycif.f90"
    printf 'do i=1,2\nexit q\nend do\nend\n' > "$W/cnexitno.f90"
    printf 'a: if (.true.) i=1\nend\n' > "$W/cnlogif.f90"
    printf '      CHARACTER*4 C\n      DO 10 C = 1, 3\n10    CONTINUE\n      END\n' > "$W/dovchar.f"
    printf '      LOGICAL L\n      DO 10 L = 1, 3\n10    CONTINUE\n      END\n' > "$W/dovlog.f"
    printf '      COMPLEX Z\n      DO 10 Z = 1, 3\n10    CONTINUE\n      END\n' > "$W/dovcmplx.f"
    printf '      INTEGER A(3)\n      DO 10 A = 1, 3\n10    CONTINUE\n      END\n' > "$W/dovarr.f"
    printf '      INTEGER N\n      PARAMETER (N = 2)\n      DO 10 N = 1, 3\n10    CONTINUE\n      END\n' > "$W/dovparam.f"
    printf 'integer, pointer :: p\ninteger, target :: t\np => t\ndo p = 1, 3\nend do\nend\n' > "$W/dovptr.f90"
    printf '      INTEGER I\n      LOGICAL L\n      L = .TRUE.\n      DO 10 I = 1, L\n10    CONTINUE\n      END\n' > "$W/dolimlog.f"
    printf '      INTEGER I\n      DO 10 I = 1, (3.0, 1.0)\n10    CONTINUE\n      END\n' > "$W/dolimcmplx.f"
    printf 'integer :: i\ndo i = 1, '\''abc'\''\nend do\nend\n' > "$W/dolimchar.f90"
    printf '      INTEGER I\n      DO 10 I = 1, 3, 0\n10    CONTINUE\n      END\n' > "$W/dostep0.f"
    printf 'real :: x\ndo x = 1.0, 3.0, 0.0\nend do\nend\n' > "$W/dostep0r.f90"
    printf '      INTEGER I\n      WRITE (*, *) (I, I = 1, .TRUE.)\n      END\n' > "$W/iodolog.f"
    printf '      CHARACTER*4 C\n      WRITE (*, *) (C, C = 1, 3)\n      END\n' > "$W/iodochar.f"
    printf '      INTEGER I\n      WRITE (*, *) (I, I = 1, 3, 0)\n      END\n' > "$W/iodostep0.f"
    printf 'integer :: i, n\nn = 3\nprint *, (i, i = 1, n, 1, 1)\nend\n' > "$W/iodosyn4.f90"
    printf 'integer :: i, n\nn = 3\nprint *, (i, i = n)\nend\n' > "$W/iodosyn1.f90"
    printf 'real :: x\ninteger :: a(3)\na = (/ (int(x), x = 1.0, 3.0) /)\nprint *, a\nend\n' > "$W/acdoreal.f90"
    printf 'integer :: i, a(3)\na = (/ (i, i = 1, 3.0) /)\nprint *, a\nend\n' > "$W/acdobound.f90"
    printf 'integer :: i, n\nn = 3\nprint *, (/ (i, i = 1, n, 1, 1) /)\nend\n' > "$W/acdosyn.f90"
    printf 'integer :: i, n\nreal :: x\nn = 3\nprint *, (/ (i, x = 1, n) /)\nend\n' > "$W/acdoprint.f90"
    printf 'integer :: i\ninteger, parameter :: q(3) = (/ (i, i = 1, 3, 0) /)\nprint *, q\nend\n' > "$W/acdostep0.f90"
    printf 'integer :: i\ninteger, parameter :: q(3) = (/ (i, i = 1.0, 3) /)\nprint *, q\nend\n' > "$W/acdocreal.f90"
    printf 'integer :: i, a(3)\ndata (a(i), i = 1, 3.0) / 3 * 0 /\nend\n' > "$W/datadoreal.f90"
    printf 'integer :: i, a(3)\ndata (a(i), i = 1, 3, 0) / 3 * 0 /\nend\n' > "$W/datadostep0.f90"
    printf 'integer :: i, a(3)\ndata (a(i), i = 1, 3, 1, 1) / 3 * 0 /\nend\n' > "$W/datadosyn.f90"
    printf 'q: integer i\nend\n' > "$W/cndecl.f90"
    printf 'if (.true.) then\nelse\nelse\nend if\nend\n' > "$W/else2.f90"
    printf 'if (.true.) then\nelse\nelse if (.true.) then\nend if\nend\n' > "$W/elseelif.f90"
    printf 'if (.true.) then\nendif(3)\nend\n' > "$W/endifjunk.f90"
    printf 'x = 1.0\nprint *, sum(x)\nend\n' > "$W/sumscal.f90"
    printf 'logical l(2)\nl = .true.\nprint *, sum(l)\nend\n' > "$W/sumlog.f90"
    printf 'integer k(2)\nk = 1\nprint *, count(k)\nend\n' > "$W/cntnum.f90"
    printf 'real a(2,2)\na = 1.0\nprint *, dot_product(a, a)\nend\n' > "$W/dotrank.f90"
    printf 'integer k(2)\nk = 1\nprint *, sum(k, foo=1)\nend\n' > "$W/sumkw.f90"
    printf 'integer k(2)\nk = 1\nprint *, size(k, 3)\nend\n' > "$W/sizedim.f90"
    printf 'real a(2), b(3)\na = 1.0\nb = 1.0\nwhere (a > 0.0)\nwhere (b > 1.0) b = 2.0\nend where\nend\n' > "$W/wherenest.f90"
    printf 'real a(2)\na = 1.0\nwhere (a > 0.0)\nif (a(1) > 0.0) a(2) = 1.0\nend where\nend\n' > "$W/whereif.f90"
    printf 'real a(2)\na = 1.0\nwhere (a > 0.0) x = 2.0\nend\n' > "$W/wherescal.f90"
    printf 'real a(2), b(2,2)\na = 1.0\nb = 1.0\nwhere (a > 0.0)\na = 2.0\nelsewhere (b < 0.0)\na = 3.0\nend where\nend\n' > "$W/wheremask.f90"
    printf 'real a(2)\na = 1.0\nwhere (a > 0.0)\na = 2.0\nelsewhere\na = 3.0\nelsewhere\na = 4.0\nend where\nend\n' > "$W/where2else.f90"
    printf 'program a\nend program b\n' > "$W/endname.f90"
    printf 'subroutine s\nend function s\n' > "$W/endkind.f90"
    printf 'i = 1\nend program p\n' > "$W/endnoname.f90"
    printf 'block data\ncommon /c/ i\nend block data q\n' > "$W/endbdname.f90"
    printf 'module m\ncontains\nsubroutine s\nend subroutine s\nend module n\n' > "$W/endmodname.f90"
    printf 'y = 2.0\nprint *, mod(p=y)\nend\n' > "$W/kwfirst.f90"
    printf 'print *, mod(a=5, a=3)\nend\n' > "$W/inkwtwo.f90"
    printf "print *, index(string='abc', 'b')\nend\n" > "$W/inkwpos.f90"
    printf 'real a(2,3), b(2,3), c(2,3)\na = 1\nb = 1\nc = matmul(a, b)\nend\n' > "$W/mmconf.f90"
    printf 'print *, sqrt(4)\nend\n' > "$W/intsqrt.f90"
    printf 'complex z\nz = 1\nprint *, tan(z)\nend\n' > "$W/cxtan.f90"
    printf 'print *, max(1, 2.0)\nend\n' > "$W/mixmax.f90"
    printf 'print *, max(1)\nend\n' > "$W/onemax.f90"
    printf "print *, ichar('ab')\nend\n" > "$W/ichar2.f90"
    printf 'integer, parameter :: n = ibits(5, 30, 10)\nend\n' > "$W/cxrange.f90"
    printf 'real, parameter :: x = sign(5.0, -1.0)\nend\n' > "$W/cxreal.f90"
    printf 'print *, f(3)\ncontains\nfunction f(n)\ncharacter(len=n) :: f\nf = "abc"\nend function\nend\n' > "$W/reslenref.f90"
    printf 'module k\ninteger, parameter :: n = 6\nend module\nmodule m\ninteger, parameter :: n = 4\ncontains\ncharacter(len=n) function f(i)\nuse k\nf = "abcdefgh"\nend function\nend module\n' > "$W/reslenhost.f90"
    printf 'module k\ninteger, parameter :: wp = 8\nend module\nmodule m\ninteger, parameter :: wp = 4\ncontains\nreal(wp) function f(i)\nuse k\nf = i\nend function\nend module\n' > "$W/reskindhost.f90"
    printf 'character*(n) function f(i)\nf = "abc"\nend\n' > "$W/reslenunk.f90"
    printf 'real a(2)\na = 1.0\nend where\nend\n' > "$W/wherestray.f90"
    printf 'real a(2)\na = 1.0\nwhere (a > 0.0)\na = 2.0\nend\n' > "$W/whereopen.f90"
    printf 'real a(2)\nwhere (1.0 > 0.0) a = 2.0\nend\n' > "$W/wherenoarr.f90"
    printf 'real a(2), m(2,2)\na = 1.0\nm = 1.0\nwhere (m > 0.0) a = 2.0\nend\n' > "$W/whereshape.f90"
    printf 'integer i\nforall (i = 1:5) i = 3\nend\n' > "$W/faidxasg.f90"
    printf 'integer a(5), i\nforall (i = 1:5, i = 1:3) a(i) = 0\nend\n' > "$W/fatwice.f90"
    printf 'integer m(3,3), i, j\nforall (i = 1:3, j = 1:i) m(i, j) = 0\nend\n' > "$W/faown.f90"
    printf 'integer a(5), i, j\nforall (i = 1:5, a(i) > 0, j = 1:3) a(i) = 0\nend\n' > "$W/famasklast.f90"
    printf 'integer a(5), i\nforall (i = 1:3,) a(i) = 0\nend\n' > "$W/fahdr.f90"
    printf 'integer a(5)\nforall (a(1) > 0) a(1) = 0\nend\n' > "$W/fahdr2.f90"
    printf 'integer a(5)\nforall (x = 1:5) a(1) = 0\nend\n' > "$W/fareal.f90"
    printf 'integer a(5)\ninteger, parameter :: n = 3\nforall (n = 1:3) a(n) = 0\nend\n' > "$W/faparam.f90"
    printf 'integer a(5), i\nforall (i = 1.0:5) a(i) = 0\nend\n' > "$W/fabound.f90"
    printf 'integer a(5), i\nforall (i = 1:5, i) a(i) = 0\nend\n' > "$W/famask.f90"
    printf 'integer i\nforall (i = 1:5) print *, i\nend\n' > "$W/fastmt.f90"
    printf 'integer a(5), i\nforall (i = 1:5)\na(i) = 0\nprint *, i\nend forall\nend\n' > "$W/fabody.f90"
    printf 'integer a(5), i\nforall (i = 1:5)\na(i) = 0\nend\n' > "$W/faopen.f90"
    printf 'i = 1\nend forall\nend\n' > "$W/fastray.f90"
    printf 'integer m(3,3), i\nforall (i = 1:3)\nforall (i = 1:3) m(i, i) = 0\nend forall\nend\n' > "$W/fanest.f90"
    printf 'integer m(3,3), i\nforall (i = 1:3)\nwhere (m(i, :) > 0) m(i, :) = 0\nend forall\nend\n' > "$W/fawhere.f90"
    printf 'integer a(3), i\nwhere (a > 0)\nforall (i = 1:3) a(i) = 0\nend where\nend\n' > "$W/wherefa.f90"
    printf 'integer a(3), i\nwhere (a > 0)\nselect case (i)\nend where\nend\n' > "$W/wheresel.f90"
    printf 'integer a(3), i\nnm: forall (i = 1:3)\na(i) = 0\nend forall other\nend\n' > "$W/faname.f90"
    printf 'integer a(3), i\nforall (i = 1:3)\na(i) = 0\nend forall nm\nend\n' > "$W/fanoname.f90"
    printf 'integer a(3), i\nnm: forall (i = 1:3) a(i) = 0\nend\n' > "$W/facname.f90"
    printf 'integer a(3), i\nlogical l\nl = .true.\nif (l) forall (i = 1:3)\na(i) = 0\nend forall\nend\n' > "$W/falogif.f90"
    printf 'logical l\nl = .true.\nif (l) do i = 1, 3\nend do\nend\n' > "$W/dologif.f90"
    printf 'logical l\nl = .true.\nif (l) if (l) then\nend if\nend\n' > "$W/iflogif.f90"
    printf 'logical l\nl = .true.\ndo i = 1, 3\nif (l) end do\nend\n' > "$W/endlogif.f90"
    printf 'integer a(5), i, sf, k\nsf(k) = k + i\nforall (i = 1:5) a(i) = sf(1)\nend\n' > "$W/fastf.f90"
    printf 'integer a(5), i1, i2, i3, i4, i5, i6, i7, i8, i9\nforall (i1 = 1:1, i2 = 1:1, i3 = 1:1, i4 = 1:1)\nforall (i5 = 1:1, i6 = 1:1, i7 = 1:1, i8 = 1:1)\nforall (i9 = 1:1) a(i9) = 0\nend forall\nend forall\nend\n' > "$W/fanine.f90"
    printf 'type cell\ntype(cell), pointer :: next\nend type\ntype(cell), target :: x(4)\ninteger i\nforall (i = 1:3) x(i)%%next => x(i + 1)%%next\nend\n' > "$W/faptrovl.f90"
    printf 'type cell\ninteger, pointer :: p\nend type\ntype(cell) :: x(4)\ninteger i\nforall (i = 1:3) x(i)%%p = x(i + 1)%%p\nend\n' > "$W/facompovl.f90"
    printf 'type cell\ninteger, allocatable :: al(:)\nend type\ntype(cell) :: y(4)\ninteger i\nforall (i = 1:3) y(i) = y(i + 1)\nend\n' > "$W/faalovl.f90"
    printf 'subroutine s(a, n)\ninteger a(*), n, i\nforall (i = 2:n) a(i) = a(i - 1)\nend\n' > "$W/faasz.f90"
    printf 'real a(3)\na = 1.0\ncall s(a)\nend\nsubroutine s(x)\nreal x(:)\nend\n' > "$W/asext.f90"
    printf 'module m\ncontains\nsubroutine s(x)\nreal x(:)\nend subroutine\nend module\nuse m\ny = 1.0\ncall s(y)\nend\n' > "$W/asscal.f90"
    printf 'module m\ncontains\nsubroutine s(x)\nreal x(:,:)\nend subroutine\nend module\nuse m\nreal a(3)\ncall s(a)\nend\n' > "$W/asrank.f90"
    printf 'subroutine s\nreal x(:)\nend\n' > "$W/aslocal.f90"
    printf 'module m\ncontains\nsubroutine s(x)\nreal x(:)\nend subroutine\nend module\nsubroutine t(y)\nuse m\nreal y(*)\ncall s(y)\nend\n' > "$W/asasz.f90"
    printf "character*2 c(2), s\nc(1) = 'ab'\nc(2) = 'cd'\ns = c\nend\n" > "$W/charwhole.f90"
    printf "character*2 c(2)\nc = 'ab'\nc = trim(c)\nend\n" > "$W/trimarr.f90"
    printf "character*2 c(3)\nc = (/ 'a', 'bb', 'cc' /)\nend\n" > "$W/aconlen.f90"
    printf 'integer n(3)\nn = 1\nn = n(1:2)\nend\n' > "$W/shpasg.f90"
    printf 'integer n(3)\nn = 1\nprint *, sum(n(1:2) + n)\nend\n' > "$W/shpop.f90"
    printf 'integer n(3)\nn = 1\nwhere (n(1:2) > 0) n = 2\nend\n' > "$W/shpwhere.f90"
    printf 'program p\nx = f()\ncontains\nfunction f()\ninteger f(3)\nf = 1\nend function\nend\n' > "$W/afnscal.f90"
    printf 'integer k(3)\nk = f()\nend\nfunction f()\ninteger f(3)\nf = 1\nend\n' > "$W/afnext.f90"
    printf 'function f(n)\ncharacter(len=*) f(2)\nf = "a"\nend\n' > "$W/afnclen.f90"
    printf 'function f()\ninteger f(2)\nf = 1\nentry g()\nf = 2\nend\n' > "$W/afnent.f90"
    printf 'module m\ninterface g\nmodule procedure f, h\nend interface\ncontains\nfunction f(x)\nreal x\nreal f(2)\nf = x\nend function\ninteger function h(i)\nh = i\nend function\nend module\nuse m\nreal a(2)\na = g(1.0)\nend\n' > "$W/afngen.f90"
    printf 'integer n(2)\nreal a(4), b(2,2)\nn = 2\na = 1.0\nb = reshape(a, n(1:2))\nend\n' > "$W/rshdyn.f90"
    printf 'real a(2), b(2)\na = 1.0\nb = 1.0\nprint *, matmul(a, b)\nend\n' > "$W/mmrank.f90"
    printf 'real a(2), b(2)\na = 1.0\nb = transpose(a)\nend\n' > "$W/trrank.f90"
    printf 'integer k(2), m(2,2)\nk = 1\nn = 1\nm = spread(k, n, 2)\nend\n' > "$W/sprdim.f90"
    printf 'real a(2)\na = merge(1.0, 2, .true.)\nend\n' > "$W/mrgty.f90"
    printf 'integer m(2,2), s(2)\nm = 1\nn = 1\ns = sum(m, n)\nend\n' > "$W/rddim.f90"
    printf 'integer m(9)\nm = 0\nm(1:5) = (/ (/ 1, 2 /), 3 /)\nend\n' > "$W/aconshp.f90"
    printf 'print *, f(3)\nend\nfunction f(n) result(r)\nr = f(n - 1)\nend\n' > "$W/recnot.f90"
    printf 'module m\ninteger :: x\nend module\nuse m\nreal :: x\nend\n' > "$W/modvredecl.f90"
    printf 'module m\nprivate\ninteger :: x\nend module\nuse m, only: x\nend\n' > "$W/privuse.f90"
    printf 'module m\npublic :: x\ninteger, private :: x\nend module\n' > "$W/privtwice.f90"
    printf 'private\nend\n' > "$W/privprog.f90"
    printf 'real :: x\nreal, pointer :: p\np => x\nend\n' > "$W/ptrtgt.f90"
    printf 'real, target :: t2(2,2)\nreal, pointer :: pv(:)\npv => t2\nend\n' > "$W/ptrrank.f90"
    printf 'integer, target :: i\nreal, pointer :: p\np => i\nend\n' > "$W/ptrtype.f90"
    printf 'program q\nreal :: x\ncall s(x)\ncontains\nsubroutine s(a)\nreal, pointer :: a\nend subroutine\nend\n' > "$W/ptrdum.f90"
    printf 'real, pointer :: p(5)\nend\n' > "$W/ptrshape.f90"
    printf 'type n\ntype(n) :: next\nend type\nend\n' > "$W/dtself.f90"
    printf 'type pt\nreal :: x, y\nend type\ntype(pt) :: p, q\nq = pt(1.0, 2.0)\np = q\nif (p == q) stop\nend\n' > "$W/dtcmp.f90"
    printf 'type pt\nreal :: x, y\nend type\ntype(pt) :: p\nx = p + 1.0\nend\n' > "$W/dtadd.f90"
    printf 'type pt\nreal :: x, y\nend type\ntype(pt) :: p\np%%z = 1.0\nend\n' > "$W/dtnocomp.f90"
    printf 'type pt\nreal :: x, y\nend type\ntype(pt) :: p\np = 1.0\nend\n' > "$W/dtasgty.f90"
    printf 'type pt\nreal :: x, y\nend type\ntype(pt) :: p\np = pt(1.0)\nend\n' > "$W/dtcons.f90"
    printf 'program p\ntype t\ninteger, save :: n = 5\nend type\nend\n' > "$W/dtattr.f90"
    printf 'program p\ntype t\nsequence\ninteger :: n = 5\nend type\ntype(t) :: x\ncommon /c/ x\nend\n' > "$W/dfltcom.f90"
    printf 'program p\ntype t\nsequence\ninteger :: n = 5\nend type\ntype(t) :: x\ninteger :: k\nequivalence (x, k)\nend\n' > "$W/dflteqv.f90"
    printf 'subroutine s(x)\ntype t\nsequence\ninteger :: n = 5\nend type\ntype(t), intent(out) :: x(:)\nend\n' > "$W/dfltout.f90"
    printf 'integer :: j => null()\nend\n' > "$W/nullnoptr.f90"
    printf 'integer, pointer :: n = 5\nend\n' > "$W/ptrinit.f90"
    printf 'subroutine s(x)\ninteger, pointer :: x => null()\nend\n' > "$W/nulldum.f90"
    printf 'function pf(k)\ntype t\nsequence\ninteger :: n\nend type\ntype(t), pointer :: pf\nallocate(pf)\nend\n' > "$W/ptrfn.f90"
    printf "logical, parameter :: l = 'a' < 1\nend\n" > "$W/cxchar.f90"
    printf 'type(nope) :: r\nend\n' > "$W/dtnone.f90"
    printf "character(len=4) :: c\nwrite (c, '(A)', advance='no') 'x'\nend\n" > "$W/advint.f90"
    printf "integer :: k\nread (*, '(I3)', size=k) k\nend\n" > "$W/advsize.f90"
    printf "print '(B)', 5\nend\n" > "$W/fmtbw.f90"
    printf 'real, target :: a(5)\nreal, pointer :: p(:)\ninteger :: iv(2)\np => a(iv)\nend\n' > "$W/vecptr.f90"
    printf 'integer :: a(5), iv(2), jv(2)\nprint *, a(iv(jv))\nend\n' > "$W/vecvec.f90"
    printf 'integer :: k\ncall random_number(k)\nend\n' > "$W/rndint.f90"
    printf 'print *, modulo(7, 2.0)\nend\n' > "$W/modmix.f90"
    printf 'integer :: v(2)\ncall date_and_time(values=v, zone=v)\nend\n' > "$W/dtkw.f90"
    printf 'integer, parameter :: v(3) = (/ 1, 2, 3 /)\nv(2) = 5\nend\n' > "$W/parrasg.f90"
    printf 'integer :: v(3) = (/ 1, 2 /)\nend\n' > "$W/initcnt.f90"
    printf 'integer :: k = (/ 1, 2 /)\nend\n' > "$W/initscal.f90"
    printf 'integer, parameter :: v(3) = (/ 1, 2, 3 /)\ninteger, parameter :: k = v\nend\n' > "$W/parrwhole.f90"
    printf 'integer, parameter :: v(3) = (/ 1, 2, 3 /)\ninteger, parameter :: k = v(4)\nend\n' > "$W/parrsub.f90"
    printf 'type t\ninteger :: a, b\nend type\ntype(t) :: x = t(1)\nend\n' > "$W/dtinitfew.f90"
    printf 'integer :: w(2,2) = reshape((/ 1, 2, 3 /), (/ 2, 2 /))\nend\n' > "$W/initresh.f90"
    # ALLOCATABLE components: what is refused
    alt='program p\ntype t\nreal, allocatable :: a(:)\nend type\n'
    printf "${alt}type(t) :: x\nx = t(1.0)\nend\n" > "$W/alcons.f90"
    printf "${alt}type(t) :: x(2), y(2)\nx = y\nend\n" > "$W/alarr.f90"
    printf "${alt}type(t) :: x\nnullify(x%%a)\nend\n" > "$W/alnull.f90"
    printf "${alt}type(t) :: x\nreal, pointer :: q(:)\nq => x%%a\nend\n" > "$W/alptr.f90"
    printf "${alt}type(t) :: x\nprint *, associated(x%%a)\nend\n" > "$W/alassoc.f90"
    printf "${alt}type(t) :: x\nprint *, x\nend\n" > "$W/alio.f90"
    printf "${alt}type u\ntype(t), allocatable :: b(:)\nend type\nend\n" > "$W/alnest.f90"
    printf "program p\ntype t\nreal, allocatable :: a\nend type\nend\n" > "$W/alscal.f90"
    printf 'program p\ntype t\ninteger, pointer :: q\nend type\ntype(t) :: x\nprint *, x\nend\n' > "$W/dtptrio.f90"
    printf 'program p\ntype t\ninteger, pointer :: q\nend type\ntype(t) :: x\nx = t(3)\nend\n' > "$W/dtptrcons.f90"
    printf 'type pt\ncharacter*3 :: c\ninteger :: i\nend type\ntype(pt) :: a(2)\nprint *, a%%c\nend\n' > "$W/dtcdiv.f90"
    printf 'type pt\ninteger :: i\nend type\ntype(pt) :: a(3)\na = eoshift(a, 1)\nend\n' > "$W/dteosh.f90"
    printf 'type pt\ninteger :: i\nend type\ntype(pt) :: b(3)\nb = (/ 1, 2, 3 /)\nend\n' > "$W/dtacon.f90"
    # a RECURSIVE host's local its internal procedure names, first seen in the host's executable text
    printf 'program p\ncall r(2)\nend\nrecursive subroutine r(n)\nimplicit integer (a-z)\nk = n\ncall in\ncontains\nsubroutine in\nprint *, k\nend subroutine\nend\n' > "$W/rechostimp.f90"
    # defined operations: a module with OPERATOR(+) and ASSIGNMENT(=) on PT
    opm='module m\ntype pt\nreal :: x\nend type\ninterface operator(+)\nmodule procedure padd\nend interface\ninterface assignment(=)\nmodule procedure pfromi\nend interface\ncontains\nfunction padd(a, b)\ntype(pt), intent(in) :: a, b\ntype(pt) :: padd\npadd%%x = a%%x + b%%x\nend function\nsubroutine pfromi(a, i)\ntype(pt), intent(out) :: a\ninteger, intent(in) :: i\na%%x = i\nend subroutine\nend module\n'
    printf "${opm}program q\nuse m\ntype(pt) :: a(3), b(3)\na = b + b\nend\n" > "$W/opaex.f90"
    printf "${opm}program q\nuse m\ntype(pt) :: a(3)\na = 1\nend\n" > "$W/opasgarr.f90"
    # Fortran 95's ELEMENTAL: what an array needs of a defined assignment, and where an elemental reference may stand
    printf 'module m\ntype pt\nreal :: x\nend type\ninterface assignment(=)\nmodule procedure pa\nend interface\ncontains\nsubroutine pa(a, b)\ntype(pt), intent(out) :: a(:)\nreal, intent(in) :: b(:)\na%%x = b\nend subroutine\nend module\nprogram q\nuse m\ntype(pt) :: a(3)\nreal :: f(3)\na = f\nend\n' > "$W/asgarrproc.f90"
    printf "program p\nreal :: x(3)\nx = 1.0\nif (cube(x) > 2.0) print *, 'no'\ncontains\nelemental real function cube(a)\nreal, intent(in) :: a\ncube = a * a * a\nend function\nend\n" > "$W/elemarg.f90"
    # LOGICAL is not INTEGER to a generic or to an operator (F90 14.1.2.3)
    glm='module m\ninterface show\nmodule procedure si\nend interface\ninterface operator(.x.)\nmodule procedure xi\nend interface\ncontains\nsubroutine si(k)\ninteger :: k\nend subroutine\ninteger function xi(a, b)\ninteger, intent(in) :: a, b\nxi = a + b\nend function\nend module\n'
    printf "${glm}program q\nuse m\nlogical :: l\ncall show(l)\nend\n" > "$W/genlog.f90"
    printf "${glm}program q\nuse m\ncall show(1 > 0)\nend\n" > "$W/genlogx.f90"
    printf "${glm}program q\nuse m\nlogical :: l\nprint *, l .x. 1\nend\n" > "$W/oplog.f90"
    printf "${opm}program q\nuse m, operator(+) => operator(-)\nend\n" > "$W/opren.f90"
    printf "${opm}program q\nuse m, only: pt, operator(*)\nend\n" > "$W/opnone.f90"
    printf "${opm}program q\nuse m\ntype(pt) :: a\na = 1.5\nend\n" > "$W/opasgty.f90"
    printf 'module m\ntype pt\nreal :: x\nend type\ninterface operator(-)\nmodule procedure ps\nend interface\ncontains\nsubroutine ps(a)\ntype(pt) :: a\nend subroutine\nend module\nprogram q\nuse m\ntype(pt) :: a, b\na = -b\nend\n' > "$W/opsub.f90"
    printf 'module m\ntype pt\nreal :: x\nend type\ninterface assignment(=)\nmodule procedure pf\nend interface\ncontains\ninteger function pf(a, b)\ntype(pt) :: a, b\npf = 0\nend function\nend module\nprogram q\nuse m\ntype(pt) :: a, b\nb = a\nend\n' > "$W/opasgfn.f90"
    printf 'module m\ninterface operator(.x.)\nend interface\nend module\n' > "$W/opempty.f90"
    printf 'module m\ninterface assignment(+)\nend interface\nend module\n' > "$W/opasgplus.f90"
    printf 'program p\ninterface g\nreal function f(x)\nend function\nsubroutine s(i)\nend subroutine\nend interface\nend\n' > "$W/genmix.f90"
    printf 'program p\ninterface g\nmodule procedure f\nend interface\nend\n' > "$W/genmodp.f90"
    printf 'subroutine s(c)\ncharacter*(*) c\ncall t(transfer(1, c))\nend\n' > "$W/trclen.f90"
    printf "character*2 c(2)\nc = 'ab'\nprint *, repeat(c, 2)\nend\n" > "$W/reparr.f90"
    printf "print *, repeat('ab', -1)\nend\n" > "$W/repneg.f90"
    printf 'integer, parameter :: k = selected_real_kind()\nend\n' > "$W/selknone.f90"
    printf 'print *, selected_int_kind(p=3)\nend\n' > "$W/selkp.f90"
    printf 'module m\ncontains\nfunction f()\ncharacter(len=*) :: f\nf = "a"\nend function\nend module\n' > "$W/modclen.f90"
    printf 'program p\ncall ext(k=1)\nend\n' > "$W/kwext.f90"
    printf 'program p\ncall s()\ncontains\nsubroutine s(i, j)\ninteger, optional :: j\nend subroutine\nend\n' > "$W/optmiss.f90"
    printf 'program p\ncall s(1, z=2)\ncontains\nsubroutine s(i, j)\ninteger, optional :: j\nend subroutine\nend\n' > "$W/kwnone.f90"
    printf 'program p\ncall s(i=1, i=2)\ncontains\nsubroutine s(i, j)\ninteger, optional :: j\nend subroutine\nend\n' > "$W/kwtwice.f90"
    printf 'program p\ncall s(j=1, 2)\ncontains\nsubroutine s(i, j)\ninteger, optional :: j\nend subroutine\nend\n' > "$W/kwpos.f90"
    printf 'program p\nk = 1\nprint *, present(k)\nend\n' > "$W/presnot.f90"
    printf 'subroutine s(i)\ninteger, optional :: j\nend\n' > "$W/optlocal.f90"
    printf 'subroutine s\ncall s\nend\n' > "$W/recsub.f90"
    printf 'function f(n) result(f)\nf = n\nend\n' > "$W/resname.f90"
    printf 'implicit none\nimplicit integer (i)\nend\n' > "$W/impmix.f90"
    printf 'i = 1\nselect case (i)\ncase (1:5)\ncase (5)\nend select\nend\n' > "$W/selovl.f90"
    printf "character c\nc = 'a'\nselect case (c)\ncase ('a':'m')\ncase ('k')\nend select\nend\n" > "$W/selcovl.f90"
    printf "i = 1\nselect case (i)\ncase ('a')\nend select\nend\n" > "$W/selty.f90"
    printf 'i = 1\nj = 1\nselect case (i)\ncase (j)\nend select\nend\n' > "$W/selconst.f90"
    printf 'i = 1\nselect case (i)\ncase default\ncase default\nend select\nend\n' > "$W/seldef2.f90"
    printf 'i = 1\nselect case (i)\nj = 1\ncase (1)\nend select\nend\n' > "$W/selstmt.f90"
    printf 'i = 1\ncase (1)\nend\n' > "$W/selstray.f90"
    printf 'i = 1\nend select\nend\n' > "$W/selend.f90"
    printf 'i = 1\nselect case (i)\ncase (1)\nend\n' > "$W/selopen.f90"
    printf 'logical l\nl = .true.\nselect case (l)\ncase (.true.:)\nend select\nend\n' > "$W/sellogr.f90"
    printf 'i = 1\ns: select case (i)\ncase (1)\nend select\nend\n' > "$W/selname.f90"
    printf 'x = 1.0\nselect case (x)\nend select\nend\n' > "$W/selreal.f90"
    printf 'i = 1\ndo\ns: select case (i)\ncase (1)\nexit s\nend select s\nend do\nend\n' > "$W/selexit.f90"
    printf 'real a(4), b(2,2)\na = 1.0\nb = reshape(a, (/2,2/), order=(/2,1,3/))\nend\n' > "$W/rshord.f90"
    printf 'integer k(3), s(3)\nk = 1\ns = 1\nk = cshift(k, s)\nend\n' > "$W/csharr.f90"
    printf 'integer m(2,3), s(2)\nm = 1\ns = 1\nm = cshift(m, s)\nend\n' > "$W/cshshp.f90"
    printf "character*2 c(3)\nc = 'ab'\nc = eoshift(c, 1, 'xyz')\nend\n" > "$W/eolen.f90"
    printf 'integer m(2,2)\nm = 1\ni = maxloc(m)\nend\n' > "$W/mlscal.f90"
    printf 'integer m(2,2)\nm = 1\ni = sum(m, 1)\nend\n' > "$W/sumscal2.f90"
    printf '      DO I = 1, 3\n      X = I\n      END\n' > "$W/opendo.f"
    printf '      IF (X .GT. 0.0) THEN\n      X = 1.0\n      END\n' > "$W/openif.f"
    printf '      X = 1.0\n      END DO\n      END\n' > "$W/straydo.f"
    printf '      DO 10 I = 1, 3\n      X = I\n      END\n' > "$W/nodo.f"
    printf '      DO 10 I = 1, 3\n      DO 20 J = 1, 2\n   10 X = I\n   20 CONTINUE\n      END\n' > "$W/crossdo.f"
    printf '      CALL PING\n      END\n      SUBROUTINE PING\n      END\n      SUBROUTINE PING\n      END\n' > "$W/twosub.f"
    printf '      X = TICK(1.0)\n      END\n      FUNCTION TICK(Y)\n      TICK = Y\n      END\n      SUBROUTINE TICK\n      END\n' > "$W/fnsub.f"
    printf '      CALL PONG\n      END\n      SUBROUTINE OUTER\n      ENTRY PONG\n      RETURN\n      END\n      SUBROUTINE PONG\n      END\n' > "$W/entsub.f"
    printf '      X = FTWO(1)\n      END\n      INTEGER FUNCTION FTWO(N)\n      FTWO = N + 1\n      END\n' > "$W/fntype.f"
    printf '      INTEGER LOK\n      I = LOK(1)\n      END\n      LOGICAL FUNCTION LOK(N)\n      LOK = N .GT. 0\n      END\n' > "$W/fnlog.f"
    printf '      WRITE (6, 10) 1\n   10 FORMAT (1X, 9HABC, I3)\n      END\n' > "$W/fmth.f"
    printf '      WRITE (6, 10) 1\n   10 FORMAT (1X, 4HWXYZ12, I3)\n      END\n' > "$W/fmtcnt.f"
    printf '      WRITE (6, 10) 1\n   10 FORMAT (1X, I)\n      END\n' > "$W/fmtwid.f"
    printf '      WRITE (6, 10) 1\n   10 FORMAT (1X, Q5)\n      END\n' > "$W/fmtlet.f"
    printf '      WRITE (6, 10) 1\n   10 FORMAT ((1X, I5)\n      END\n' > "$W/fmtpar.f"
    printf "      WRITE (6, '(1X, F)') 2.5\n      END\n" > "$W/fmtcon.f"
    printf '      WRITE (6, 10) 5\n   10 FORMAT (1X, I10.20)\n      END\n' > "$W/fmtiwm.f"
    printf '      PRINT * 1234\n      END\n' > "$W/prcomma.f"
    printf '      INTEGER I\n      READ * I\n      END\n' > "$W/rdcomma.f"
    printf "      READ ('(I4)') M\n      END\n" > "$W/intnofmt.f"
    printf '      CHARACTER*8 B\n      WRITE (B) 3.5\n      END\n' > "$W/intunf.f"
    printf "      CHARACTER*6 G\n      G = 'KLMNOP'\n      WRITE (6, *) G(0:4)\n      END\n" > "$W/sub0.f"
    printf "      CHARACTER*6 G\n      G(2:7) = 'R'\n      END\n" > "$W/sublen.f"
    printf '      DO 10 I = 1, 2\n   10 GO TO 20\n   20 CONTINUE\n      END\n' > "$W/doterm1.f"
    printf '      DO 10 I = 1, 2\n   10 IF (I - 1) 20, 20, 20\n   20 CONTINUE\n      END\n' > "$W/doterm2.f"
    printf '      DO 10 I = 1, 2\n      IF (I .GT. 0) THEN\n   10 END IF\n      END\n' > "$W/doterm3.f"
    printf 'do i = 1, 2\n  if (i == 1) i = 5\nend do\nend\n' > "$W/dovar1.f90"
    printf 'do i = 1, 2\n  read (*, *) i\nend do\nend\n' > "$W/dovar2.f90"
    printf 'do i = 1, 2\n  do i = 1, 3\n  end do\nend do\nend\n' > "$W/dovar3.f90"
    printf 'integer :: a(3), i\nforall (i = 1:3) a(i) = f(i)\ncontains\ninteger function f(k)\ninteger :: k\nf = k\nend function f\nend\n' > "$W/purefa.f90"
    printf 'program p\ncontains\npure integer function f(k)\ninteger, intent(in) :: k\nf = g(k)\nend function f\ninteger function g(k)\ninteger :: k\ng = k\nend function g\nend program p\n' > "$W/pureimp.f90"
    printf 'program p\ninteger :: k\ncall s(k)\ncontains\nsubroutine s(a)\ninteger, intent(in) :: a\na = 2\nend subroutine s\nend program p\n' > "$W/intin.f90"
    printf 'program p\ncall s(1)\ncontains\nsubroutine s(a, b)\ninteger :: a, b\nend subroutine s\nend program p\n' > "$W/argn.f90"
    printf 'program p\ncall s(1, 2)\ncontains\nsubroutine s(a)\ninteger :: a\nend subroutine s\nend program p\n' > "$W/argn2.f90"
    printf 'program p\ncall s(1.0)\ncontains\nsubroutine s(a)\ninteger :: a\nend subroutine s\nend program p\n' > "$W/argty.f90"
    printf 'program p\ncall s((/ 1, 2 /))\ncontains\nsubroutine s(a)\ninteger, intent(in) :: a\nend subroutine s\nend program p\n' > "$W/argarr.f90"
    printf 'program p\ncall s(1)\ncontains\nsubroutine s(a)\ninteger, intent(in) :: a(2)\nend subroutine s\nend program p\n' > "$W/argsca.f90"
    printf 'program p\ncall s(5)\ncontains\nsubroutine s(a)\ninteger, intent(out) :: a\na = 1\nend subroutine s\nend program p\n' > "$W/argout.f90"
    printf 'subroutine q(b)\ninteger, intent(in) :: b\ncall s(b)\ncontains\nsubroutine s(a)\ninteger, intent(inout) :: a\na = 1\nend subroutine s\nend subroutine q\nend\n' > "$W/arginout.f90"
    printf 'pure integer function f(n)\ninteger, intent(in) :: n\nprint *, n\nf = n\nend function f\nend\n' > "$W/pureio.f90"
    printf 'pure integer function f(n)\ninteger :: n\nf = n\nend function f\nend\n' > "$W/puredum.f90"
    printf 'pure subroutine s(n)\ninteger, intent(in) :: n\ncommon /c/ k\nk = n\nend subroutine s\nend\n' > "$W/purecom.f90"
    printf 'module m\ninterface g\nmodule procedure a, b\nend interface\ncontains\nsubroutine a(x)\ninteger :: x\nend subroutine a\nsubroutine b(y)\ninteger :: y\nend subroutine b\nend module m\nuse m\ncall g(1)\nend\n' > "$W/genamb.f90"
    printf 'module a\ninteger :: k = 1\ncontains\nsubroutine s\nend subroutine s\nend module a\nmodule b\ninteger :: k = 2\ncontains\nsubroutine s\nend subroutine s\nend module b\nprogram p\nuse a\nuse b\nprint *, k\nend program p\n' > "$W/useamb.f90"
    printf 'module a\ninteger :: k = 1\ncontains\nsubroutine s\nend subroutine s\nend module a\nmodule b\ninteger :: k = 2\ncontains\nsubroutine s\nend subroutine s\nend module b\nprogram p\nuse a\nuse b\ncall s\nend program p\n' > "$W/useambc.f90"
    printf "integer :: i\nreal :: r\ncharacter(len=9) :: c\nwrite (6, *, end=9) 1\n9 continue\nend\n" > "$W/ioendw.f90"
    printf "integer :: i\nreal :: r\ncharacter(len=9) :: c\nread (5, *, iostat=r) i\n9 continue\nend\n" > "$W/iostatr.f90"
    printf "integer :: i\nreal :: r\ncharacter(len=9) :: c\nread (5, *, err=9, err=9) i\n9 continue\nend\n" > "$W/iotwice.f90"
    printf "integer :: i\nreal :: r\ncharacter(len=9) :: c\nwrite (6, *, rec=1) 1\n9 continue\nend\n" > "$W/iorecst.f90"
    printf "integer :: i\nreal :: r\ncharacter(len=9) :: c\nopen (10, access='weird')\n9 continue\nend\n" > "$W/ioaccv.f90"
    printf "integer :: i\nreal :: r\ncharacter(len=9) :: c\nclose (10, status='old')\n9 continue\nend\n" > "$W/ioclsv.f90"
    printf "integer :: i\nreal :: r\ncharacter(len=9) :: c\ninquire (10, exist=i)\n9 continue\nend\n" > "$W/ioinqt.f90"
    printf "integer :: i\nreal :: r\ncharacter(len=9) :: c\ninquire (10, file='a', number=i)\n9 continue\nend\n" > "$W/ioinqb.f90"
    printf "integer :: i\nreal :: r\ncharacter(len=9) :: c\nwrite ('abc', *) 1\n9 continue\nend\n" > "$W/iointc.f90"
    printf "integer :: i\nreal :: r\ncharacter(len=9) :: c\nwrite (*, nml=foo)\n9 continue\nend\n" > "$W/ionmlf.f90"
    printf "print '(0i3)', 5\nend\n" > "$W/fmtzr.f90"
    printf "print '(t0,i3)', 5\nend\n" > "$W/fmttz.f90"
    printf "print '(a0)', 5\nend\n" > "$W/fmtaz.f90"
    printf "print '(z)', 5\nend\n" > "$W/fmtzw.f90"
    printf 'subroutine s(x)\nreal, optional :: x\nend subroutine s\ncall s(1.0)\nend\n' > "$W/optext.f90"
    printf 'elemental function f(a)\nreal, intent(in) :: a(:)\nf = 1.0\nend function f\nend\n' > "$W/elemarr.f90"
    printf 'module m\ntype t\nprivate\nreal :: x\nend type t\nend module m\nuse m\ntype(t) :: v\nv%%x = 1.0\nend\n' > "$W/privcomp.f90"
    printf 'module m\ntype t\nprivate\nreal :: x\nend type t\nend module m\nuse m\ntype(t) :: v\nv = t(1.0)\nend\n' > "$W/privcon.f90"
    printf 'type t\ninteger :: i\nend type t\ntype(t) :: v\ncommon /b/ v\nend\n' > "$W/seqcom.f90"
    printf 'type t\ninteger :: i\nend type t\ntype(t) :: v\ninteger :: k\nequivalence (v, k)\nend\n' > "$W/seqeqv.f90"
    printf "      INTEGER K\n      DATA K /Z'12G4'/\n      END\n" > "$W/bozdig.f"
    printf "      INTEGER K\n      DATA K /-O'17'/\n      END\n" > "$W/bozneg.f"
    printf "      COMPLEX C\n      DATA C /Z'3F800000'/\n      END\n" > "$W/bozcx.f"
    printf "      K = IAND(1, 2.0)\n      END\n" > "$W/bitty.f"
    printf "      K = IBITS(5, 1)\n      END\n" > "$W/bitnarg.f"
    printf "      K = 1\n      CALL MVBITS(K, 0, 1, K)\n      END\n" > "$W/mvbnarg.f"
    printf "      INCLUDE 'nosuch'\n      END\n" > "$W/incnone.f"
    printf "      INTEGER K\n      REAL K\n      END\n" > "$W/typetwice.f"
    printf "      INTEGER FUNCTION F(X)\n      INTEGER F\n      F = 1\n      END\n" > "$W/typetwice2.f"
    printf "      K = 1\n" > "$W/noendfile.f"
    printf "      SUBROUTINE S\n      K = 1\n      SUBROUTINE T\n      END\n" > "$W/noend2.f"
    printf "      PROGRAM\n      END\n" > "$W/progform.f"
    printf "      SUBROUTINE S X)\n      END\n" > "$W/subform.f"
    printf "      SUBROUTINE S(X) BIND(C)\n      END\n" > "$W/subjunk.f"
    printf "      PROGRAM P, Q\n      END\n" > "$W/progjunk.f"
    printf "      INTEGER\n      END\n" > "$W/declnone.f"
    printf "      INTEGER I1, I2,\n      END\n" > "$W/declcomma.f"
    printf "      K = 1\n 10   K = 2\n 10   K = 3\n      END\n" > "$W/labtwice.f"
    printf "      IMPLICIT NONE\n      IMPLICIT NONE\n      END\n" > "$W/nonetwice.f"
    printf "      IF (K) K = 1\n      END\n" > "$W/ifnotlog.f"
    printf "      IF (K + 1) THEN\n      END IF\n      END\n" > "$W/ifnotlog2.f"
    printf "      WRITE (2.5, *) K\n      END\n" > "$W/unitreal.f"
    printf "      REWIND (.TRUE.)\n      END\n" > "$W/unitlog.f"
    printf "      LOGICAL L\n      L = 2.5\n      END\n" > "$W/asglog.f"
    printf "      X = .TRUE.\n      END\n" > "$W/asgnum.f"
    printf "      I = 9999999999\n      END\n" > "$W/bigint.f"
    printf "      CHARACTER*1 A\n      DATA (A(I:I), I = 0, 0) /1*'#'/\n      END\n" > "$W/datasubout.f"
    printf "      F(X) = G(X) + 1.0\n      G(X) = F(X) * 2.0\n      Y = F(1.0)\n      END\n" > "$W/stfself.f"
    printf "      K = 1 + 'A'\n      END\n" > "$W/opchar.f"
    printf "      K = -'A'\n      END\n" > "$W/opnegch.f"
    printf "      LOGICAL L\n      K = 2 ** L\n      END\n" > "$W/oplogar.f"
    printf "      LOGICAL L\n      L = .NOT. 5\n      END\n" > "$W/opnotint.f"
    printf "      LOGICAL L\n      L = 1 .AND. 2\n      END\n" > "$W/opandint.f"
    printf "      LOGICAL L\n      L = L .EQV. 1\n      END\n" > "$W/opeqvint.f"
    printf "      LOGICAL L, M\n      L = L .LT. M\n      END\n" > "$W/oprellog.f"
    printf "      K = ABS('AB')\n      END\n" > "$W/inabsch.f"
    printf "      CHARACTER*3 C\n      C = MIN('FOO', 'BAR')\n      END\n" > "$W/inminch.f"
    printf "      K = MAX(1, .TRUE.)\n      END\n" > "$W/inmaxlog.f"
    printf "      K = MAX(1, 2, 'A')\n      END\n" > "$W/inmax3ch.f"
    printf "      COMPLEX C\n      C = CONJG(1)\n      END\n" > "$W/inconjg.f"
    printf "      X = AIMAG(1.0)\n      END\n" > "$W/inaimag.f"
    printf "      K = ISHFT(.TRUE., 1)\n      END\n" > "$W/inbitlog.f"
    printf "      K = IABS(1.5)\n      END\n" > "$W/iniabs.f"
    printf "      DOUBLE PRECISION D\n      D = DSQRT(2.0)\n      END\n" > "$W/indsqrt.f"
    printf "      X = AMAX1(1, 2)\n      END\n" > "$W/inamax1.f"
    printf "      X = FLOAT(1.5)\n      END\n" > "$W/infloat.f"
    printf "      DOUBLE PRECISION D\n      D = DMOD(1.0, 2.0)\n      END\n" > "$W/indmod.f"
    printf "      INCLUDE 'incloop'\n      END\n" > "$W/incself.f"
    printf "C     the text includes itself\n      INCLUDE 'incloop'\n" > "$W/incloop.inc"
    printf "      INCLUDE (INCBAD)\n      X = 1.0\n      END\n" > "$W/incerr.f"
    printf "      REAL Y\n      DIMENSION A(3) B(2)\n" > "$W/incbad.inc"
    printf "      INCLUDE 'incok'\n      GO TO 99\n      END\n" > "$W/incafter.f"
    printf "      SUBROUTINE S(Y)\n      A = Y\n      INTEGER A\n      Y = A\n      END\n" > "$W/latetype.f"
    printf "      X = 1.0\n      DIMENSION B(3)\n      END\n" > "$W/latedim.f"
    printf "      X = 1.0\n      EXTERNAL F\n      END\n" > "$W/lateext.f"
    printf "      X = 1.0\n      INTRINSIC SIN\n      END\n" > "$W/lateintr.f"
    printf "      N = 0\n      GO TO 10\n      DO 20 I = 1, 3\n   10 N = N + 1\n   20 CONTINUE\n      END\n" > "$W/dojumpin.f"
    # lengths with no type behind them were the default type, without a word
    printf "      INTEGER*8 N\n      N = 1\n      END\n" > "$W/len8.f"
    printf "      REAL X*16\n      X = 1\n      END\n" > "$W/len16.f"
    printf "      LOGICAL*2 L\n      END\n" > "$W/lenlog2.f"
    printf "      IMPLICIT INTEGER*8 (A-Z)\n      END\n" > "$W/lenimp.f"
    printf "      INTEGER*8 FUNCTION F(I)\n      F = I\n      END\n" > "$W/lenfn8.f"
    printf "      FUNCTION F*8(I)\n      F = I\n      END\n" > "$W/lenfnbare.f"
    # a CHARACTER length that is not a constant: where it may not be
    printf "program q\ninteger :: n = 3\ncharacter(len=n) :: a\nend\n" > "$W/autoprog.f90"
    printf "subroutine q(n)\ninteger :: n\ncharacter(len=n), save :: a\nend\n" > "$W/autosave.f90"
    printf "subroutine q(n)\ninteger :: n\ncharacter(len=n), allocatable :: a(:)\nend\n" > "$W/autoalloc.f90"
    printf "function f(n)\ninteger :: n\ncharacter(len=n) :: f\nf = 'a'\nend\n" > "$W/autores.f90"
    printf "subroutine q(n)\ninteger :: n\ncharacter(len=n) :: a\ncommon /c/ a\nend\n" > "$W/autocom.f90"
    # a DATA among the executable statements is read ahead of them, and
    # its error said once, on its own line; a name not declared, once
    printf "      X = 1.0\n      DATA Y /2.0, 3.0/\n      END\n" > "$W/latedataerr.f"
    printf "program p\nimplicit none\ninteger :: n\nn = 2\nprint *, total(5)\ncontains\nsubroutine inner()\nprint *, n\nend subroutine inner\nend program p\n" > "$W/notdecl2.f90"
    # specifications gfortran refuses that f77 had taken without a word
    printf "      IMPLICIT REAL (A-C), INTEGER (B)\n      END\n" > "$W/impl2.f"
    printf "      REAL A(2)\n      DIMENSION A(3)\n      END\n" > "$W/dim2.f"
    printf "      SUBROUTINE S\n      COMMON /C/ A\n      SAVE A\n      A = 1.0\n      END\n" > "$W/savecom.f"
    printf "      SUBROUTINE S(A)\n      SAVE A\n      A = 1.0\n      END\n" > "$W/savearg.f"
    printf "      FUNCTION F()\n      COMMON /C/ F\n      END\n" > "$W/comfn.f"
    printf "      LOGICAL L\n      DATA L /1/\n      END\n" > "$W/datalog.f"
    printf "      INTEGER I\n      DATA I /.TRUE./\n      END\n" > "$W/dataint.f"
    printf "      REAL A\n      DATA A /1.0/, A /2.0/\n      END\n" > "$W/data2.f"
    printf "      BLOCK DATA\n      END\n      BLOCK DATA\n      END\n" > "$W/bdata2.f"
    printf "      PARAMETER (PI = 4.0 * ATAN(1.0))\n      PRINT *, PI\n      END\n" > "$W/paratan.f"
    printf "      PARAMETER (PI = 4.0 * FOO(1.0))\n      PRINT *, PI\n      END\n" > "$W/parafn.f"
    printf "allocatable :: w\nend\n" > "$W/allocnr.f90"
    printf "subroutine s\nreal :: x\nintent(in) :: x\nend\n" > "$W/intentloc.f90"
    printf "      FUNCTION F()\n      DATA F /1.0/\n      END\n" > "$W/datafn.f"
    printf "subroutine s\ncharacter line*8, lit*1\nlit(i) = line(i:i)\nline = 'ab'\nprint *, f(1)\ncontains\ncharacter function f(j)\nf = lit(j)\nend function f\nend subroutine s\n" > "$W/hoststf.f90"
    printf "      INTEGER I\n      IMPLICIT REAL (A-C)\n      END\n" > "$W/implate.f"
    # constants past their type's range were an infinity or wrapped
    printf "      X = 3.4E39\n      END\n" > "$W/rbig.f"
    printf "      DOUBLE PRECISION D\n      D = 1.0D309\n      END\n" > "$W/dbig.f"
    printf "x = 3.4e39_4\nend\n" > "$W/rbigk.f90"
    printf "      I = 2147483648\n      END\n" > "$W/ibig31.f"
    # a logical constant's kind other than 4; a character constant's kind
    printf "print *, .true._8\nend\n" > "$W/lkind8.f90"
    printf "print *, 1_'ab'\nend\n" > "$W/ckind.f90"
    # a quote past column 72 left the constant open, taken to the margin
    printf "      PRINT *, 'ABCDEFGHIJKLMNOPQRSTUVWXYZABCDEFGHIJKLMNOPQRSTUVWXYZABCDEFGHIJ12345678\n      END\n" > "$W/openstr.f"
    printf "      PRINT *, 'NEVER CLOSED\n      END\n" > "$W/openstr2.f"
    # an internal procedure inside another compiled
    printf "program h\ncall a\ncontains\nsubroutine a\ncall b\ncontains\nsubroutine b\nend subroutine b\nend subroutine a\nend program h\n" > "$W/nestint.f90"
    # past 8,192 characters a statement was refused once a character
    printf "x = 1%s\nend\n" "$(printf ' + 1%.0s' $(seq 4200))" > "$W/toolong.f90"
    # past 63 characters two names were one
    printf "integer :: n%s\nend\n" "$(printf 'x%.0s' $(seq 63))" > "$W/longname.f90"
    printf "      DATA M /B'102'/\n      END\n" > "$W/badbin.f"
    printf "      DATA M /Z'11112222333344445'/\n      END\n" > "$W/hex65.f"
    printf "      I = 1\n      J = 2\n      K = 3\n" > "$W/incok.inc"
    for c in "noend:line 3: PROGRAM statement inside a subprogram: the END before it is missing" \
             "twomain:line 3: more than one main program" \
             "nolabel:line 2: statement label 99 is referred to but never defined" \
             "nocomma:line 1: unexpected text after the statement" \
             "callline:line 2: unexpected text after the statement" \
             "lenfn:line 1: G is REAL here but COMPLEX*16 where it is defined (line 3)" \
             "recfn:line 4: a FUNCTION's name is its result here: a recursive reference needs RESULT" \
             "recnot:line 4: F is not RECURSIVE: it cannot reference itself" \
             "modvredecl:line 5: X is a module's, by USE: it cannot be declared again" \
             "privuse:line 5: X is PRIVATE in module M" \
             "privtwice:line 3: X is said PUBLIC or PRIVATE twice" \
             "privprog:line 1: PUBLIC and PRIVATE are a module's" \
             "ptrtgt:line 3: a pointer's target has the TARGET or POINTER attribute" \
             "ptrrank:line 3: a pointer's target is of its rank" \
             "ptrtype:line 3: a pointer's target is of its type and kind" \
             "ptrdum:line 3: a POINTER dummy argument needs a POINTER actual" \
             "ptrshape:line 1: an ALLOCATABLE or POINTER array's shape is (:), (:,:) ..., its bounds given by ALLOCATE or =>" \
             "dtself:line 3: a component of its own type is a POINTER" \
             "dtcmp:line 7: no OPERATOR(==) here for these operands" \
             "dtadd:line 5: no OPERATOR(+) here for these operands" \
             "dtnocomp:line 5: the type PT has no component Z" \
             "dtasgty:line 5: a value of another type for a structure" \
             "dtcons:line 5: the structure constructor PT needs 2 values" \
             "dtattr:line 3: SAVE is no attribute of a component: POINTER, DIMENSION or ALLOCATABLE" \
             "dfltcom:line 8: a structure of a type with default initialization cannot be in COMMON" \
             "dflteqv:line 9: a structure of a type with default initialization cannot be in an EQUIVALENCE" \
             "dfltout:line 7: an INTENT(OUT) assumed-shape or assumed-size array of a type with default initialization or ALLOCATABLE components is not supported" \
             "nullnoptr:line 1: => NULL() is a POINTER's initial value" \
             "ptrinit:line 1: a POINTER's initial value is => NULL()" \
             "nulldum:line 2: a dummy argument cannot be given an initial value" \
             "ptrfn:line 7: an ALLOCATABLE or POINTER FUNCTION result is not supported" \
             "cxchar:line 1: a COMPLEX value, or a CHARACTER and a number, compared in a constant expression" \
             "dtnone:line 1: no derived type NOPE here" \
             "advint:line 2: ADVANCE= is for an external file and an explicit format" \
             "advsize:line 2: SIZE= and EOR= are a READ's with ADVANCE=" \
             "fmtbw:line 1: FORMAT: B needs a width, Bw or Bw.m" \
             "vecptr:line 4: a section with a vector subscript is not supported here" \
             "vecvec:line 2: a vector subscript with a vector subscript of its own is not supported" \
             "rndint:line 2: RANDOM_NUMBER's HARVEST is REAL or DOUBLE PRECISION" \
             "modmix:line 1: MODULO's arguments are both INTEGER or both REAL of one kind" \
             "dtkw:line 2: DATE_AND_TIME's ZONE is a CHARACTER scalar" \
             "parrasg:line 2: cannot assign to a PARAMETER" \
             "initcnt:line 1: an initial value with another number of elements than the array" \
             "initscal:line 1: an array value for a scalar" \
             "parrwhole:line 2: a PARAMETER array where a scalar constant is wanted" \
             "parrsub:line 2: a PARAMETER array's subscript is an INTEGER constant within its bounds" \
             "dtinitfew:line 4: too few values in a structure constructor" \
             "initresh:line 1: RESHAPE's SOURCE has another number of elements than its SHAPE" \
             "alcons:line 6: a structure constructor of T, a type with ALLOCATABLE components, is not supported" \
             "alarr:line 6: an array assignment of structures with ALLOCATABLE components is not supported" \
             "alnull:line 6: an ALLOCATABLE component is no POINTER" \
             "alptr:line 7: a pointer to an ALLOCATABLE component is not supported" \
             "alassoc:line 6: an ALLOCATABLE component is no POINTER" \
             "alio:line 6: a structure with a POINTER or ALLOCATABLE component is no I/O item (F90 9.4.2)" \
             "alnest:line 7: an ALLOCATABLE component of a type with ALLOCATABLE components is not supported" \
             "alscal:line 3: an ALLOCATABLE array needs its rank, as (:) or (:,:)" \
             "dtptrio:line 6: a structure with a POINTER or ALLOCATABLE component is no I/O item (F90 9.4.2)" \
             "dtptrcons:line 6: a pointer's target is a variable" \
             "opaex:line 26: a defined operation in an array expression needs an ELEMENTAL procedure" \
             "asgarrproc:line 19: a defined assignment whose procedure takes arrays is not supported" \
             "elemarg:line 4: an ELEMENTAL procedure's array argument is not supported here" \
             "genlog:line 20: no procedure of the generic SHOW takes these arguments" \
             "genlogx:line 19: no procedure of the generic SHOW takes these arguments" \
             "oplog:line 20: no OPERATOR(.X.) here for these operands" \
             "opasgarr:line 26: a value of another type for an array of structures" \
             "opren:line 24: an operator is named in a USE's ONLY list, not renamed" \
             "opnone:line 24: module M has no OPERATOR(*)" \
             "opasgty:line 26: a value of another type for a structure" \
             "opsub:line 16: an operator's procedure is a FUNCTION" \
             "opasgfn:line 17: an ASSIGNMENT(=)'s procedure is a SUBROUTINE" \
             "opempty:line 3: a generic interface with no procedure" \
             "opasgplus:line 2: ASSIGNMENT(=) is the only assignment" \
             "dteosh:line 5: EOSHIFT of structures needs a BOUNDARY" \
             "dtacon:line 5: a value of another type for an array of structures" \
             "rechostimp:line 6: K: a RECURSIVE procedure's local in its internal procedures is not supported yet" \
             "dtcdiv:line 6: a component of an array of structures whose size does not divide the structure's is not supported yet" \
             "genmix:line 7: a generic's procedures are all FUNCTIONs or all SUBROUTINEs" \
             "genmodp:line 3: MODULE PROCEDURE is in a module's generic interface (F90 12.3.2.1)" \
             "trclen:line 3: TRANSFER's CHARACTER MOLD needs a length known here" \
             "reparr:line 3: REPEAT's arguments are scalars" \
             "repneg:line 1: REPEAT's NCOPIES is less than 0" \
             "selknone:line 1: SELECTED_REAL_KIND takes P, R or both" \
             "selkp:line 1: SELECTED_INT_KIND takes one argument, R" \
             "modclen:line 6: a module FUNCTION of assumed CHARACTER length is not supported" \
             "kwext:line 2: keyword arguments to EXT need an explicit interface" \
             "optmiss:line 2: no actual argument for I, which is not OPTIONAL, of S" \
             "kwnone:line 2: S has no dummy argument Z" \
             "kwtwice:line 2: the dummy argument I of S has two actuals" \
             "kwpos:line 2: a positional argument after a keyword argument" \
             "presnot:line 3: PRESENT needs an OPTIONAL dummy argument" \
             "optlocal:line 2: OPTIONAL is a dummy argument's" \
             "recsub:line 2: S is not RECURSIVE: it cannot call itself" \
             "resname:line 1: a FUNCTION's RESULT has a name of its own" \
             "impmix:line 2: IMPLICIT NONE is the only IMPLICIT statement of its unit" \
             "wholearr:line 2: a whole array in an expression is not supported yet" \
             "alloceq:line 4: an ALLOCATABLE array cannot be in an EQUIVALENCE" \
             "allocarg:line 2: an ALLOCATABLE dummy argument is not supported" \
             "allocshape:line 1: an ALLOCATABLE or POINTER array's shape is (:), (:,:) ..., its bounds given by ALLOCATE or =>" \
             "aconshape:line 2: the array constructor has 2 values for 3 elements" \
             "cppdef:line 1: only the preprocessor's conditionals are supported (#if, #ifdef, #ifndef, #elif, #else, #endif)" \
             "cppopen:line 3: #if without #endif" \
             "freeamp:line 1: & in the middle of a line" \
             "freestr:line 2: a character constant runs off the line" \
             "kindq:line 1: kind 16 of this type is not supported" \
             "kindi8:line 1: kind 8 of this type is not supported" \
             "kindlit:line 1: the kind of a constant must be digits or an INTEGER named constant, not K" \
             "kindlit16:line 1: REAL kind 16 is not supported" \
             "ibexec:line 4: an interface body holds declarations only" \
             "ibredecl:line 6: F has an interface body: it is not declared again" \
             "usenone:line 1: no module NOSUCH: neither in this file before the USE, nor a .mod file of it here" \
             "useintr:line 1: USE, INTRINSIC and USE :: are Fortran 2003, not supported" \
             "genmiss:line 11: no procedure of the generic G takes these arguments" \
             "cndup:line 3: the construct name A is used twice" \
             "cnvar:line 3: A is a variable; it cannot name a construct" \
             "cnvar2:line 3: A is a construct name, not a variable" \
             "cnlab:line 2: the end of a named DO needs the construct name A" \
             "cnendx:line 2: END DO names A; the construct has no name" \
             "cnendnone:line 2: END DO needs the construct name A" \
             "cnelse:line 2: ELSE names B; the construct is A" \
             "cnelif:line 2: ELSE IF names B; the construct is A" \
             "cnexitif:line 2: EXIT names A, an IF construct, not a DO (EXIT from an IF is Fortran 2008)" \
             "cncycif:line 3: CYCLE names A, an IF construct, not a DO" \
             "cnexitno:line 2: EXIT names Q, which is no construct around it" \
             "cnlogif:line 1: a construct name is on a block IF, not a logical IF" \
             "cndecl:line 1: a construct name is on DO, IF (...) THEN, SELECT CASE, WHERE (...) or FORALL (...) only" \
             "else2:line 3: a second ELSE in one IF construct" \
             "elseelif:line 3: ELSE IF after ELSE" \
             "endifjunk:line 2: unexpected text after END IF" \
             "sumscal:line 2: SUM needs an array" \
             "sumlog:line 3: SUM of a LOGICAL array" \
             "cntnum:line 3: COUNT needs a LOGICAL array" \
             "dotrank:line 3: DOT_PRODUCT needs arrays of rank 1" \
             "sumkw:line 3: the arguments of SUM are not ones it takes" \
             "sizedim:line 3: DIM= of SIZE is outside the array's rank" \
             "wherenest:line 5: the shapes of a WHERE's mask and the mask of a WHERE inside it do not conform" \
             "whereif:line 4: a WHERE construct holds array assignments only" \
             "wherescal:line 3: a WHERE assigns to arrays, not to a scalar or an element" \
             "wheremask:line 6: the shapes of a WHERE's mask and its ELSEWHERE's do not conform" \
             "where2else:line 7: an ELSEWHERE after the WHERE construct's ELSEWHERE with no mask" \
             "endname:line 2: the name on this END is not its unit's (A)" \
             "endkind:line 2: this END names another kind of unit: END SUBROUTINE ends this one" \
             "endnoname:line 2: the name on this END is not its unit's, which has none" \
             "endbdname:line 3: the name on this END is not its unit's, which has none" \
             "endmodname:line 5: the name on this END is not its unit's (M)" \
             "kwfirst:line 2: MOD's first argument by keyword (P=) is not supported" \
             "inkwtwo:line 1: an argument is given twice" \
             "inkwpos:line 1: an argument by position after one by keyword" \
             "mmconf:line 4: MATMUL's arrays do not conform: the last extent of the first is the first of the second" \
             "intsqrt:line 1: SQRT needs a REAL argument, not an INTEGER" \
             "cxtan:line 3: TAN takes no COMPLEX argument" \
             "mixmax:line 1: MAX's arguments are not of one type" \
             "onemax:line 1: MAX needs at least two arguments" \
             "ichar2:line 1: ICHAR and IACHAR take one character" \
             "cxrange:line 1: an argument of IBITS is out of its range" \
             "cxreal:line 1: SIGN of a REAL in a constant expression is not supported (Fortran 2003)" \
             "reslenref:line 1: the result length of F is not known where it is referenced" \
             "reslenhost:line 9: the length of this FUNCTION's result is one in its host and another here" \
             "reskindhost:line 9: the kind of this FUNCTION's result is one in its host and another here" \
             "reslenunk:line 2: this FUNCTION's CHARACTER length is not a constant known here" \
             "wherestray:line 3: END WHERE without WHERE" \
             "whereopen:WHERE without END WHERE" \
             "wherenoarr:line 2: WHERE needs a LOGICAL array for its mask" \
             "whereshape:line 4: the shapes of a WHERE's mask and its assignment do not conform" \
             "faidxasg:line 2: a FORALL's index is not assigned in it" \
             "fatwice:line 2: a FORALL's header names an index once" \
             "faown:line 2: a FORALL's bounds and strides name no index of its own header" \
             "famasklast:line 2: a FORALL's mask is the last thing in its header" \
             "fahdr:line 2: a FORALL's header is name = first : last [: stride], ... [, mask]" \
             "fahdr2:line 2: a FORALL's header is name = first : last [: stride], ... [, mask]" \
             "fareal:line 2: a FORALL index is a scalar INTEGER variable" \
             "faparam:line 3: a FORALL index is a scalar INTEGER variable" \
             "fabound:line 2: a FORALL's bounds and strides are scalar INTEGER expressions" \
             "famask:line 2: a FORALL's mask is a scalar LOGICAL expression" \
             "fastmt:line 2: a FORALL statement's statement is an assignment or a pointer assignment" \
             "fabody:line 4: a FORALL construct holds assignments, pointer assignments and FORALLs only" \
             "faopen:FORALL without END FORALL" \
             "fastray:line 2: END FORALL without FORALL" \
             "fanest:line 3: a FORALL's index names an index of the FORALL it is in" \
             "fawhere:line 3: a WHERE in a FORALL is not supported" \
             "wherefa:line 3: a WHERE construct holds array assignments only" \
             "wheresel:line 3: a WHERE construct holds array assignments only" \
             "faname:line 4: END FORALL names OTHER; the construct is NM" \
             "fanoname:line 4: END FORALL names NM; the construct has no name" \
             "facname:line 2: a construct name is on DO, IF (...) THEN, SELECT CASE, WHERE (...) or FORALL (...) only" \
             "falogif:line 4: a logical IF's statement neither begins nor ends a construct" \
             "dologif:line 3: a logical IF's statement neither begins nor ends a construct" \
             "iflogif:line 3: a logical IF's statement neither begins nor ends a construct" \
             "endlogif:line 4: a logical IF's statement neither begins nor ends a construct" \
             "fastf:line 3: a FORALL index that a statement function of the unit names is not supported" \
             "fanine:line 4: a FORALL has at most 8 indexes, those of the FORALLs around it counted" \
             "faptrovl:line 6: a FORALL pointer assignment that reads what it assigns is not supported" \
             "facompovl:line 6: a FORALL assignment through a POINTER or ALLOCATABLE component that reads what it assigns is not supported" \
             "faalovl:line 6: a FORALL assignment of structures with ALLOCATABLE components that reads what it assigns is not supported" \
             "faasz:line 3: a FORALL assignment to an assumed-size array that reads what it assigns is not supported" \
             "asext:line 3: S has an assumed-shape dummy argument: it needs an explicit interface" \
             "asscal:line 9: an assumed-shape dummy needs an array or a section as its actual" \
             "asrank:line 9: an actual of rank 1 for an assumed-shape dummy of rank 2" \
             "aslocal:line 2: a shape of (:) is an assumed-shape dummy's or an ALLOCATABLE array's" \
             "asasz:line 10: an assumed-size array cannot be the actual of an assumed-shape dummy" \
             "charwhole:line 4: a whole CHARACTER array in an expression is not supported yet" \
             "trimarr:line 3: TRIM's argument is a scalar" \
             "aconlen:line 2: the values of an array constructor differ in length" \
             "shpasg:line 3: the shapes in an array expression do not conform" \
             "shpop:line 3: the shapes in an array expression do not conform" \
             "shpwhere:line 3: the shapes of a WHERE's mask and its assignment do not conform" \
             "afnscal:line 2: an array-valued FUNCTION where a scalar is wanted" \
             "afnext:line 2: F is array-valued: it needs an explicit interface" \
             "afnclen:line 1: an array-valued FUNCTION of assumed CHARACTER length is not supported" \
             "afnent:line 1: ENTRY in an array-valued FUNCTION is not supported" \
             "afngen:line 17: an array-valued FUNCTION through a generic of scalar and array-valued ones is not supported yet" \
             "rshdyn:line 5: RESHAPE's SHAPE must be an array of constant size, 1 to 7" \
             "mmrank:line 4: MATMUL needs a matrix and a matrix, or a matrix and a vector" \
             "trrank:line 3: TRANSPOSE needs an array of rank 2" \
             "sprdim:line 4: DIM= of SPREAD is supported only as a constant" \
             "mrgty:line 2: MERGE's TSOURCE and FSOURCE differ in type" \
             "rddim:line 4: DIM= of a reduction of an array of rank above 1 is supported only as a constant" \
             "aconshp:line 3: the shapes in an array expression do not conform" \
             "selovl:line 4: a value is in two CASEs of one SELECT CASE" \
             "selcovl:line 5: a value is in two CASEs of one SELECT CASE" \
             "selty:line 3: a CASE value has the type of SELECT CASE's expression" \
             "selconst:line 4: a CASE value is a constant" \
             "seldef2:line 4: a second CASE DEFAULT in one SELECT CASE" \
             "selstmt:line 3: only a CASE statement may follow SELECT CASE" \
             "selstray:line 2: CASE without SELECT CASE" \
             "selend:line 2: END SELECT without SELECT CASE" \
             "selopen:SELECT CASE without END SELECT" \
             "sellogr:line 4: a LOGICAL CASE value is no range" \
             "selname:line 4: END SELECT needs the construct name S" \
             "selreal:line 2: SELECT CASE needs an INTEGER, LOGICAL or CHARACTER expression" \
             "selexit:line 5: EXIT names S, a SELECT CASE construct, not a DO (EXIT from it is Fortran 2008)" \
             "rshord:line 3: RESHAPE's ORDER has a value for each dimension of the result" \
             "csharr:line 4: SHIFT is a scalar, or an array of rank one less than the array's" \
             "cshshp:line 4: SHIFT's shape is not the array's without dimension DIM" \
             "eolen:line 3: EOSHIFT's BOUNDARY differs in length from its ARRAY" \
             "mlscal:line 3: MAXLOC without DIM= gives an array, not a scalar" \
             "sumscal2:line 3: SUM with DIM= of an array of rank above 1 gives an array, not a scalar" \
             "opendo:DO without END DO" \
             "openif:IF block without END IF" \
             "straydo:line 2: END DO without DO" \
             "nodo:DO 10 is never closed by a statement labelled 10" \
             "crossdo:DO 10 is never closed by a statement labelled 10" \
             "twosub:line 5: PING is already a subprogram or ENTRY name (line 3)" \
             "fnsub:line 6: TICK is already a subprogram or ENTRY name (line 3)" \
             "entsub:line 7: PONG is already a subprogram or ENTRY name (line 4)" \
             "fntype:line 1: FTWO is REAL here but INTEGER where it is defined (line 3)" \
             "fnlog:line 2: LOK is INTEGER here but LOGICAL where it is defined (line 4)" \
             "fmth:line 2: FORMAT: the format ends without its )" \
             "fmtcnt:line 2: FORMAT: a count with no descriptor after it" \
             "fmtwid:line 2: FORMAT: I needs a width" \
             "fmtlet:line 2: FORMAT: Q is no edit descriptor" \
             "fmtpar:line 2: FORMAT: the format ends without its )" \
             "fmtcon:line 1: FORMAT: F needs a width" \
             "fmtiwm:line 2: FORMAT: Iw.m needs m no more than w" \
             "prcomma:line 1: a comma after the format, before the list" \
             "rdcomma:line 2: a comma after the format, before the list" \
             "intnofmt:line 1: an internal file is a CHARACTER variable" \
             "intunf:line 2: a CHARACTER unit is an internal file and needs a format" \
             "sub0:line 3: substring outside its string" \
             "sublen:line 2: substring outside its string" \
             "doterm1:line 2: a GO TO cannot end DO 10: CONTINUE can" \
             "doterm2:line 2: an arithmetic IF cannot end DO 10: CONTINUE can" \
             "doterm3:line 3: END IF cannot end DO 10: CONTINUE can" \
             "dovar1:line 2: I cannot be changed inside the DO loop it controls" \
             "dovar2:line 2: I cannot be changed inside the DO loop it controls" \
             "dovar3:line 2: I cannot be changed inside the DO loop it controls" \
             "purefa:line 2: F is not PURE: a FORALL refers only to PURE procedures" \
             "pureimp:line 5: G is not PURE: a PURE procedure refers only to PURE procedures" \
             "intin:line 7: A is INTENT(IN): its procedure cannot change it" \
             "argn:line 2: no actual argument for B, which is not OPTIONAL, of S" \
             "argn2:line 2: S takes 1 arguments, not 2" \
             "argty:line 2: the argument A of S is INTEGER, not REAL" \
             "argarr:line 2: the argument A of S is a scalar, not an array" \
             "argsca:line 2: the argument A of S is an array, not a scalar" \
             "argout:line 2: the argument A of S may be changed there: its actual must be a variable" \
             "arginout:line 3: the argument A of S may be changed there: its actual cannot be INTENT(IN)" \
             "pureio:line 3: PRINT is not allowed in a PURE procedure" \
             "puredum:N, a dummy argument of a PURE FUNCTION, must be INTENT(IN)" \
             "purecom:line 4: a PURE procedure cannot change K, which is not its own" \
             "genamb:line 14: two procedures of the generic G take these arguments" \
             "useamb:line 16: K is ambiguous: two modules used here have one" \
             "useambc:line 16: S is ambiguous: two modules used here have one" \
             "ioendw:line 4: END= is a READ's" \
             "iostatr:line 4: IOSTAT= needs an INTEGER variable" \
             "iotwice:line 4: ERR= is given twice" \
             "iorecst:line 4: REC= is for a direct-access file, without *, a NAMELIST or END=" \
             "ioaccv:line 4: ACCESS= is one of: SEQUENTIAL DIRECT" \
             "ioclsv:line 4: STATUS= is one of: KEEP DELETE" \
             "ioinqt:line 4: EXIST= needs a LOGICAL variable" \
             "ioinqb:line 4: INQUIRE is by UNIT= or by FILE=, not both" \
             "iointc:line 4: an internal file is a CHARACTER variable" \
             "ionmlf:line 4: NML= names a NAMELIST group" \
             "fmtzr:line 1: FORMAT: a repeat count of zero" \
             "fmttz:line 1: FORMAT: T, TL and TR take a column" \
             "fmtaz:line 1: FORMAT: A0 is no width" \
             "fmtzw:line 1: FORMAT: Z needs a width, Zw or Zw.m" \
             "optext:line 4: S has an OPTIONAL dummy argument: it needs an explicit interface" \
             "elemarr:A, a dummy argument of an ELEMENTAL procedure, must be a scalar and no POINTER" \
             "privcomp:line 9: the components of T are PRIVATE to the module M" \
             "privcon:line 9: the components of T are PRIVATE to the module M" \
             "seqcom:line 5: V is of the type T, which needs SEQUENCE to be in COMMON" \
             "seqeqv:line 6: V is of the type T, which needs SEQUENCE to be in EQUIVALENCE" \
             "bozdig:line 2: bad hexadecimal constant" \
             "bozneg:line 2: a sign cannot precede a binary, octal or hexadecimal constant" \
             "bozcx:a hexadecimal or octal constant cannot initialize a COMPLEX item" \
             "bitty:line 1: IAND needs INTEGER arguments" \
             "bitnarg:line 1: wrong number of arguments to a bit intrinsic" \
             "mvbnarg:line 2: MVBITS needs five arguments" \
             "incnone:f77: line 1: INCLUDE: no file nosuch" \
             "typetwice:line 2: K already has a type" \
             "typetwice2:line 2: F already has a type" \
             "noendfile:the file ends before its last unit's END" \
             "subform:line 1: unexpected text after the statement" \
             "subjunk:line 1: unexpected text after the statement" \
             "noend2:a program unit begins before the END of the one before it" \
             "progform:line 1: PROGRAM needs a name" \
             "progjunk:line 1: unexpected text after the PROGRAM statement's name" \
             "declnone:line 1: a declaration needs the name it declares" \
             "declcomma:line 1: a declaration needs the name it declares" \
             "labtwice:line 3: statement label 10 is on two statements" \
             "nonetwice:line 2: IMPLICIT NONE twice in one unit" \
             "ifnotlog:line 1: an IF's condition is a LOGICAL expression" \
             "ifnotlog2:line 1: an IF's condition is a LOGICAL expression" \
             "unitreal:line 1: a unit is an INTEGER expression" \
             "unitlog:line 1: a unit is an INTEGER expression" \
             "asglog:line 2: a LOGICAL variable is assigned a LOGICAL expression" \
             "asgnum:line 1: a LOGICAL value for a numeric variable" \
             "bigint:line 1: an INTEGER constant too large for an INTEGER" \
             "datasubout:A: DATA for a subscript or substring outside the variable" \
             "stfself:line 3: a statement function references itself" \
             "opchar:line 1: an arithmetic operator's operand is CHARACTER" \
             "opnegch:line 1: an arithmetic operator's operand is CHARACTER" \
             "oplogar:line 2: an arithmetic operator's operand is LOGICAL" \
             "opnotint:line 2: a logical operator's operand is not LOGICAL" \
             "opandint:line 2: a logical operator's operand is not LOGICAL" \
             "opeqvint:line 2: a logical operator's operand is not LOGICAL" \
             "oprellog:line 2: a relational operator's operand is LOGICAL: .EQV. and .NEQV. compare those" \
             "inabsch:line 1: ABS needs numeric arguments, not CHARACTER" \
             "inminch:line 2: MIN needs numeric arguments, not CHARACTER" \
             "inmaxlog:line 1: MAX needs numeric arguments, not LOGICAL" \
             "inmax3ch:line 1: MAX needs numeric arguments, not CHARACTER" \
             "inconjg:line 2: CONJG needs a COMPLEX argument" \
             "inaimag:line 1: AIMAG needs a COMPLEX argument" \
             "inbitlog:line 1: ISHFT needs INTEGER arguments" \
             "iniabs:line 1: IABS needs INTEGER arguments" \
             "indsqrt:line 2: DSQRT needs DOUBLE PRECISION arguments" \
             "inamax1:line 1: AMAX1 needs REAL arguments" \
             "infloat:line 1: FLOAT needs INTEGER arguments" \
             "indmod:line 2: DMOD needs DOUBLE PRECISION arguments" \
             "dovchar:line 2: a DO variable is a scalar INTEGER, REAL or DOUBLE PRECISION variable" \
             "dovlog:line 2: a DO variable is a scalar INTEGER, REAL or DOUBLE PRECISION variable" \
             "dovcmplx:line 2: a DO variable is a scalar INTEGER, REAL or DOUBLE PRECISION variable" \
             "dovarr:line 2: a DO variable is a scalar INTEGER, REAL or DOUBLE PRECISION variable" \
             "dovparam:line 3: a DO variable is a scalar INTEGER, REAL or DOUBLE PRECISION variable" \
             "dovptr:line 4: a POINTER as a DO variable is not supported" \
             "dolimlog:line 4: a loop control's first value, limit and step are INTEGER, REAL or DOUBLE PRECISION expressions" \
             "dolimcmplx:line 2: a loop control's first value, limit and step are INTEGER, REAL or DOUBLE PRECISION expressions" \
             "dolimchar:line 2: a loop control's first value, limit and step are INTEGER, REAL or DOUBLE PRECISION expressions" \
             "dostep0:line 2: a loop control's step is not zero" \
             "dostep0r:line 2: a loop control's step is not zero" \
             "iodolog:line 2: a loop control's first value, limit and step are INTEGER, REAL or DOUBLE PRECISION expressions" \
             "iodochar:line 2: a DO variable is a scalar INTEGER, REAL or DOUBLE PRECISION variable" \
             "iodostep0:line 2: a loop control's step is not zero" \
             "iodosyn4:line 3: a loop control is variable = first, last [, step]" \
             "iodosyn1:line 3: a loop control is variable = first, last [, step]" \
             "acdoreal:line 3: an array constructor's implied-DO variable is a scalar INTEGER variable" \
             "acdobound:line 2: an array constructor's implied DO has INTEGER expressions for its first value, limit and step" \
             "acdosyn:line 3: a loop control is variable = first, last [, step]" \
             "acdoprint:line 4: an array constructor's implied-DO variable is a scalar INTEGER variable" \
             "acdostep0:line 2: a loop control's step is not zero" \
             "acdocreal:line 2: an implied DO among constants has INTEGER constants for its first value, limit and step" \
             "datadoreal:line 2: an implied DO among constants has INTEGER constants for its first value, limit and step" \
             "datadostep0:line 2: a loop control's step is not zero" \
             "datadosyn:line 2: a loop control is variable = first, last [, step]" \
             "incself:f77: incloop line 2: INCLUDE of a text being read: incloop" \
             "incerr:f77: INCBAD line 2: unexpected text after the statement" \
             "latetype:line 3: a type statement after the first executable statement" \
             "latedim:line 2: DIMENSION after the first executable statement" \
             "lateext:line 2: EXTERNAL after the first executable statement" \
             "lateintr:line 2: INTRINSIC after the first executable statement" \
             "dojumpin:line 4: a jump from before a DO loop into its range" \
             "latedataerr:line 2: more DATA values than variables" \
             "impl2:line 1: the letter B already has an IMPLICIT type" \
             "dim2:line 2: A already has its dimensions" \
             "savecom:line 4: A is in COMMON: SAVE /block/ saves it" \
             "savearg:line 3: A is a dummy argument, which cannot be SAVEd" \
             "comfn:line 2: a FUNCTION's result cannot be in COMMON" \
             "datalog:line 2: a numeric value for a LOGICAL item in DATA" \
             "dataint:line 2: a LOGICAL value for a numeric item in DATA" \
             "data2:line 3: A is given an initial value twice" \
             "bdata2:line 3: a second unnamed BLOCK DATA" \
             "paratan:line 1: ATAN in a constant expression is not supported (Fortran 2003)" \
             "parafn:line 1: FOO is not a function a constant expression may use" \
             "allocnr:line 1: an ALLOCATABLE array needs its rank, as (:) or (:,:)" \
             "intentloc:line 3: INTENT is a dummy argument's" \
             "datafn:line 2: a FUNCTION's result cannot appear in DATA" \
             "hoststf:line 8: LIT is its host's statement function: using one in an internal procedure is not supported" \
             "implate:line 2: IMPLICIT after a specification other than PARAMETER" \
             "notdecl2:line 5: TOTAL is not declared (IMPLICIT NONE)" \
             "autoprog:line 3: a CHARACTER length that is not a constant is only for a subprogram's dummies and variables" \
             "autosave:line 4: an automatic object cannot be in COMMON, SAVEd, initialized, or in an EQUIVALENCE" \
             "autoalloc:line 4: an ALLOCATABLE or POINTER CHARACTER's length must be a constant" \
             "autores:line 3: a function result whose length is not a constant is not supported" \
             "autocom:line 5: a CHARACTER whose length is not a constant cannot be in COMMON" \
             "rbig:line 1: a constant too large for REAL" \
             "dbig:line 2: a constant too large for DOUBLE PRECISION" \
             "rbigk:line 1: a constant too large for REAL" \
             "ibig31:line 1: an INTEGER constant too large for an INTEGER" \
             "lkind8:line 1: LOGICAL kind 8 is not supported" \
             "ckind:line 1: a kind before a character constant is not supported" \
             "openstr:line 1: a character constant runs off the line" \
             "openstr2:line 1: a character constant runs off the line" \
             "nestint:line 6: an internal procedure cannot contain internal procedures" \
             "toolong:line 1: statement too long" \
             "len8:line 1: INTEGER*8 is not supported" \
             "len16:line 1: REAL*16 is not supported" \
             "lenlog2:line 1: LOGICAL*2 is not supported" \
             "lenimp:line 1: INTEGER*8 is not supported" \
             "lenfn8:line 1: INTEGER*8 is not supported" \
             "lenfnbare:line 1: a length after the name of a FUNCTION with no type is not supported" \
             "longname:line 1: a name longer than 63 characters is not supported" \
             "badbin:line 1: bad binary constant" \
             "hex65:line 1: bad hexadecimal constant" \
             "incafter:f77: line 3: statement label 99 is referred to but never defined"; do
        b="${c%%:*}"; msg="${c#*:}"
        f="$W/$b.f"; for e in F f90; do [ -f "$W/$b.$e" ] && f="$W/$b.$e"; done
        if (cd "$W" && "$F77" "$f" "$W/$b.s") >"$W/$b.err" 2>&1; then
            report "refuse:$b" 1 "compiled"
        elif ! grep -qF "$msg" "$W/$b.err"; then
            report "refuse:$b" 1 "said: $(head -1 "$W/$b.err")"
        elif [ "$(grep -cF "$msg" "$W/$b.err")" != 1 ]; then
            report "refuse:$b" 1 "said it $(grep -cF "$msg" "$W/$b.err") times"
        else
            report "refuse:$b" 0
        fi
    done
fi

# --- Gate: what Fortran 95 deleted ------------------------------------
# Its Annex B.1 -- a DO variable or loop control that is not INTEGER, a
# branch to an END IF from outside its IF construct, PAUSE, ASSIGN with
# the assigned GO TO and the assigned FORMAT, the H edit descriptor -- is
# compiled as before, and in free form each is said once, as a warning.
# The same statements in fixed form, where the file may be FORTRAN 77 and
# each of them the standard's own, compile without a word.  The programs
# are written to be both: one statement a line, a label at its start.
if [ -x "$F77" ]; then
    printf 'do x = 1.0, 2.0\nend do\nend\n' > "$W/wdoreal.f90"
    printf 'double precision d\ndo d = 1, 2\nend do\nend\n' > "$W/wdodble.f90"
    printf 'do i = 1, 2.5\nend do\nend\n' > "$W/wdolim.f90"
    printf 'print *, (x, x = 1.0, 2.0)\nend\n' > "$W/wiodo.f90"
    printf 'go to 10\nif (i .gt. 0) then\ni = 1\n10 end if\nend\n' > "$W/wendiffwd.f90"
    printf 'if (i .gt. 0) then\ni = 1\n10 end if\ni = i + 1\nif (i .lt. 5) go to 10\nend\n' > "$W/wendifback.f90"
    printf 'pause\nend\n' > "$W/wpause.f90"
    printf 'assign 10 to l\n10 continue\nend\n' > "$W/wassign.f90"
    printf 'l = 0\ngo to l, (10)\n10 continue\nend\n' > "$W/wagoto.f90"
    printf 'l = 0\nprint l, 5\n10 format (i5)\nend\n' > "$W/wafmt.f90"
    printf 'print 10\n10 format (2Hab, 2Hcd)\nend\n' > "$W/whedit.f90"
    printf 'print '\''(2Hab)'\''\nend\n' > "$W/whchar.f90"
    # none of these is one: a branch to an END IF from inside its
    # construct, INTEGER loop controls, an X after a count
    printf 'if (i .gt. 0) then\nif (i .gt. 1) go to 10\ni = 1\n10 end if\ndo i = 1, 3\nend do\nprint 20, (i, i = 1, 2)\n20 format (2(1x, i5))\nend\n' > "$W/wnone.f90"
    for c in "wdoreal:line 1: warning: a DO variable or a loop control expression that is not INTEGER is a feature Fortran 95 deleted" \
             "wdodble:line 2: warning: a DO variable or a loop control expression that is not INTEGER is a feature Fortran 95 deleted" \
             "wdolim:line 1: warning: a DO variable or a loop control expression that is not INTEGER is a feature Fortran 95 deleted" \
             "wiodo:line 1: warning: a DO variable or a loop control expression that is not INTEGER is a feature Fortran 95 deleted" \
             "wendiffwd:line 4: warning: a branch to an END IF from outside its IF construct is a feature Fortran 95 deleted" \
             "wendifback:line 5: warning: a branch to an END IF from outside its IF construct is a feature Fortran 95 deleted" \
             "wpause:line 1: warning: PAUSE is a feature Fortran 95 deleted" \
             "wassign:line 1: warning: ASSIGN is a feature Fortran 95 deleted" \
             "wagoto:line 2: warning: the assigned GO TO is a feature Fortran 95 deleted" \
             "wafmt:line 2: warning: an assigned FORMAT is a feature Fortran 95 deleted" \
             "whedit:line 2: warning: the H edit descriptor is a feature Fortran 95 deleted" \
             "whchar:line 1: warning: the H edit descriptor is a feature Fortran 95 deleted" \
             "wnone:"; do
        b="${c%%:*}"; msg="${c#*:}"; want=1
        [ -z "$msg" ] && want=0
        # the fixed-form twin: the statement from column 7, the label before it
        sed -E -e 's/^([0-9]+) /\1      /' -e 't' -e 's/^/      /' "$W/$b.f90" > "$W/$b.f"
        if ! (cd "$W" && "$F77" "$W/$b.f90" "$W/$b.s") >"$W/$b.err" 2>&1; then
            report "warn:$b" 1 "did not compile: $(head -1 "$W/$b.err")"
        elif [ "$(grep -c "warning:" "$W/$b.err")" != "$want" ]; then
            report "warn:$b" 1 "$(grep -c "warning:" "$W/$b.err") warnings"
        elif [ "$want" = 1 ] && ! grep -qF "$msg" "$W/$b.err"; then
            report "warn:$b" 1 "said: $(head -1 "$W/$b.err")"
        elif ! (cd "$W" && "$F77" "$W/$b.f" "$W/$b.s") >"$W/$b.err" 2>&1; then
            report "warn:$b" 1 "fixed form did not compile: $(head -1 "$W/$b.err")"
        elif [ -s "$W/$b.err" ]; then
            report "warn:$b" 1 "fixed form said: $(head -1 "$W/$b.err")"
        else
            report "warn:$b" 0
        fi
    done
fi

# --- Gate: programs the runtime must stop ----------------------------
# tests/stop/<name>.f must print exactly <name>.expected, then stop with
# exit status 2 and <name>.msg on stderr (stdin: <name>.in, if any).  Not
# in f77/: gfortran is no oracle for these -- iorecur.f, I/O inside I/O,
# is allowed by F2003 for an internal unit and gfortran does it; F77
# forbids it (fort370 issue 39).
if [ -x "$F77" ]; then
    for f in "$HERE"/stop/*.f; do
        [ -e "$f" ] || continue
        b="$(basename "$f" .f)"
        IN="/dev/null"
        [ -f "$HERE/stop/$b.in" ] && IN="$HERE/stop/$b.in"
        if ! "$F77" "$f" "$W/stop-$b.s" >"$W/stop-$b.cc.log" 2>&1 ||
           ! "$AS" "$W/stop-$b.s" "$W/stop-$b.s32o" >/dev/null 2>&1 ||
           ! "$LD" -o "$W/stop-$b.s32x" --mmio 64K "$RT/crt0.s32o" "$W/stop-$b.s32o" "$LIBF77" \
                 "$RT/libm.s32a" "$RT/libc_mmio.s32a" "$RT/libs32.s32a" >/dev/null 2>&1; then
            report "stop:$b" 1 "build"; continue
        fi
        (cd "$W" && "$EMU" "$W/stop-$b.s32x" < "$IN" 2>"$W/stop-$b.err") \
            | grep -vE "^Starting execution|^HALT at|^$|^Program halted|^Instructions|^Cycles|^Wall|^Performance|^MMIO|^Exit code" \
            > "$W/stop-$b.got"
        (cd "$W" && "$EMU" "$W/stop-$b.s32x" < "$IN" >/dev/null 2>&1); src=$?
        if [ "$src" != 2 ]; then
            report "stop:$b" 1 "exit $src, not 2"
        elif ! diff -q "$HERE/stop/$b.expected" "$W/stop-$b.got" >/dev/null 2>&1; then
            report "stop:$b" 1 "output differs from $b.expected"
            diff "$HERE/stop/$b.expected" "$W/stop-$b.got" | head -6
        elif ! grep -qF "$(cat "$HERE/stop/$b.msg")" "$W/stop-$b.err"; then
            report "stop:$b" 1 "said: $(head -1 "$W/stop-$b.err")"
        else
            report "stop:$b" 0
        fi
    done
fi

# --- Report: math libcalls emitted -----------------------------------
# INFORMATIONAL, not a failure.  fortran/ lives in the tree's ordinary
# universe, not selfhost's closed one: the compiler may use the host to
# target SLOW-32, and the emulators may use their environment to run
# SLOW-32 code.  slow32-dbt linking host libm and intercepting ~37 math
# symbols is therefore sanctioned, not a cheat -- sbasic.s32x carries
# sqrt/atan2/floor and runs them on the host under the DBT by design.
#
# What this reports is a code-quality fact worth watching: the libm
# calls a program's OWN code makes.  Arithmetic and SQRT stay hardware
# instructions; EXP, LOG, ATAN2, the trig functions and real-exponent **
# emit libm names so the DBT can intercept them (trans1.f, sumsq.f).
# The LINPACK kernel has none.  Printed rather than enforced.
#
# Read from the program's assembly, not its linked .s32x: libf77 is one
# object that calls libm itself (complex arithmetic, the intrinsic
# wrappers), and one math symbol links the whole math_soft member, so
# every linked program carries every name (docs/plans/fortran77.md) --
# a report from the .s32x listed all ~40 names for all ~75 programs and
# said nothing about any of them.
INTERCEPTABLE="sqrt sqrtf sin cos tan asin acos atan atan2 atan2f sinh cosh tanh exp log log10 pow powf ceil floor round trunc fabs fmod fmodf sinf cosf tanf asinf acosf atanf sinhf coshf tanhf expf logf log10f ceilf floorf roundf truncf fabsf"
leaked=""
for f in "$HERE"/f77/*.f; do
    [ -e "$f" ] || continue
    b="$(basename "$f" .f)"
    "$F77" "$f" "$W/$b.lm.s" >/dev/null 2>&1 || continue
    for n in $INTERCEPTABLE; do
        # a call, or a tail call: jal rN, name
        if grep -Eq "^[[:space:]]*jal r[0-9]+, $n\$" "$W/$b.lm.s"; then
            leaked="$leaked $b:$n"
        fi
    done
done
if [ -z "$leaked" ]; then
    printf "  %-24s none (all FP is hardware instructions)\n" "math-libcalls:"
else
    printf "  %-24s%s\n" "math-libcalls:" "$leaked"
fi

# --heap-size: 40 MB of ALLOCATE needs more than the 16 MB a program has
printf 'real, allocatable :: a(:)\nallocate (a(10000000), stat=i)\nprint *, i\nend\n' > "$W/heapsz.f90"
for hs in "16M 5014" "64M 0"; do
    set -- $hs
    if (cd "$W" && S32_F77="$F77" S32_LIBF77="$LIBF77" S32_AS="$AS" S32_LD="$LD" S32_RT="$RT" \
            "$FDIR/compile.sh" --heap-size "$1" heapsz.f90 -o heapsz.s32x) >"$W/heapsz.log" 2>&1 \
       && "$EMU" "$W/heapsz.s32x" 2>/dev/null </dev/null | grep -q "^ *$2\$"; then
        report "heap-size:$1" 0
    else
        report "heap-size:$1" 1
    fi
done

# A file that can only be read: OPEN without ACTION= takes it for READ, and a
# WRITE to it is an error.  (It was lost, with IOSTAT= 0.)  Root can write
# any file, so there is nothing to see there.
if [ "$(id -u)" -ne 0 ]; then
    echo ab > "$W/rofile.txt"; chmod 444 "$W/rofile.txt"
    cat > "$W/rofile.f90" <<'EOF'
character(10) :: a, b
do i = 1, 2
  if (i == 1) open (10, file='rofile.txt')
  if (i == 2) open (10, file='rofile.txt', status='old')
  inquire (10, action=a)
  read (10, '(a)') b
  rewind 10
  write (10, *, iostat=j) 5
  print *, trim(a), ' ', trim(b), j
  close (10)
end do
open (10, file='rofile.txt', action='readwrite', iostat=j)
print *, j
end
EOF
    printf ' READ ab           1\n READ ab           1\n           1\n' > "$W/rofile.want"
    if (cd "$W" && S32_F77="$F77" S32_LIBF77="$LIBF77" S32_AS="$AS" S32_LD="$LD" S32_RT="$RT" \
            "$FDIR/compile.sh" rofile.f90 -o rofile.s32x && "$EMU" rofile.s32x 2>/dev/null </dev/null > rofile.raw) >"$W/rofile.log" 2>&1 \
       && grep -E "^ (READ ab)? +1\$" "$W/rofile.raw" > "$W/rofile.out" \
       && cmp -s "$W/rofile.out" "$W/rofile.want" && [ "$(cat "$W/rofile.txt")" = ab ]; then
        report "readonly-file" 0
    else
        report "readonly-file" 1
    fi
fi

echo
echo "$PASS passed, $FAIL failed"
[ -z "$SKIPPED" ] || echo "fortran: SKIPPED:$SKIPPED -- no host compiler / oracle for them here; this is not a full run"
[ "$FAIL" -eq 0 ]
