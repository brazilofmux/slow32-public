#!/bin/bash
# compile.sh [--tp] [--heap-size SIZE] prog.pas [prog.s32x [unit.pas ...]]
# -- a Pascal program
# through p7, assembled and linked with p7's run-time and the C library,
# and with any segments named after it (units compiled the same way).
# P7= names the compiler: by default out/p7, the host build; a .s32x
# (selfhost.sh's out/p7.s32x) runs on the DBT.
#
# --tp: the program is Turbo Pascal (docs/plans/turbo.md); p7 is told so by
# a {$MODE TURBO} put before its first line, as TP itself refuses one.
# Its units (uses) are found as NAME.pas, any case, beside the program, in
# a units directory there, or in pascal/units.  p7, written in ISO Pascal,
# cannot open a file by name, so this script hands it one text: the used
# units' texts, dependencies first, each after a {$UNITTEXT} line, then the
# program after {$MAINTEXT}.  p7 reads each unit's interface and passes
# over the rest.  Each unit is compiled to an object of its own the same
# way, with the texts of the units it needs ahead of it, and linked in.
#
# The files a Turbo text includes ({$I name}) this script puts in their
# places, marked so that p7 tells an error at the file's own line.
#
# --heap-size: the storage for new, 16M unless given (s32-ld's sizes).
#
# -c: compile only, to an object (prog.s32o by default), not linked: a
# Turbo unit compiled on its own.
#
# --ulib (or P7ULIB=1): p7 finds the units by name instead of in the
# stream: this script makes one library of the unit directories' files
# (each after a line of chr(28) and its name, as pasc370 presents an
# MVS partitioned data set), gives p7 the main text alone with
# {$UNITLIB}, and the library as its third file.
set -euo pipefail
P="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(dirname "$P")"
# the tools and the C run-time: the tree's, or (S32_AS=, S32_LD=, S32_RT=,
# DBT=) an installed set -- slow32:p7's /opt/slow32
S32_AS="${S32_AS:-$ROOT/tools/assembler/slow32asm}"
S32_LD="${S32_LD:-$ROOT/tools/linker/s32-ld}"
S32_RT="${S32_RT:-$ROOT/runtime}"
DBT="${DBT:-$ROOT/tools/dbt/slow32-dbt}"
P7RT="${P7RT:-$P/out/p7rt.s32o}"     # p7's run-time
TP=0
HEAP=16M
ONLY=0
ULIB="${P7ULIB:-0}"
ME="${P7_DRIVER:-compile.sh}"         # what messages call this: s32p7 in the image
usage() {
    echo "usage: $ME [--tp] [--heap-size SIZE] prog.pas [prog.s32x [segment.pas ...]]" >&2
    echo "       $ME [--tp] -c prog.pas [prog.s32o]" >&2
    exit 2
}
while :; do
    case "${1:-}" in
        --tp) TP=1; shift ;;
        -c) ONLY=1; shift ;;
        --heap-size) [ $# -ge 2 ] || usage; HEAP="$2"; shift 2 ;;
        --ulib) ULIB=1; shift ;;
        -*) echo "$ME: unknown option: $1" >&2; usage ;;
        *) break ;;
    esac
done
[ $# -gt 0 ] || usage
SRC="$1"
if [ $ONLY = 1 ]; then OUTX="${2:-${SRC%.*}.s32o}"
else OUTX="${2:-${SRC%.*}.s32x}"; fi
shift; [ $# -gt 0 ] && shift
if [ $ONLY = 1 ] && [ $# -gt 0 ]; then usage; fi
for f in "$SRC" "$@"; do
    [ -f "$f" ] || { echo "$ME: no such file: $f" >&2; exit 2; }
done
# the second name is the output's: a segment put there by mistake is not
# to be written over
case "$OUTX" in
    -* | *.[pP][aA][sS])
        echo "$ME: the output would be $OUTX" >&2; usage ;;
esac
P7="${P7:-}"
if [ -z "$P7" ]; then
    bash "$P/build.sh"
    P7="$P/out/p7"
fi
WORK="$(mktemp -d "${TMPDIR:-/tmp}/p7.XXXXXX")"
trap 'rm -rf "${WORK:?}"' EXIT
# P7 may be the self-hosted compiler, a .s32x run on the DBT
p7() {
    local lib=()
    [ "$ULIB" = 1 ] && lib=("$WORK/ulib.txt")
    case "$P7" in
        *.s32x) "$DBT" "$P7" "$1" "$2" ${lib[@]+"${lib[@]}"} || true ;;
        *) "$P7" "$1" "$2" ${lib[@]+"${lib[@]}"} || true ;;
    esac
    if [ "$(tail -1 "$2" 2>/dev/null)" != "# p7: 0 errors" ]; then
        [ -n "${what:-}" ] && echo "$ME: in $what"
        exit 1
    fi
    "$S32_AS" "$2" "${2%.s}.s32o" >/dev/null
}
# the units a Pascal text uses, lower case, comments and strings aside
usesof() {
    awk '{ t = t $0 "\n" } END {
        s = ""; n = length(t); i = 1
        while (i <= n) {
            c = substr(t, i, 1)
            if (c == "{") { while (i <= n && substr(t, i, 1) != "}") i++; i++; s = s " "; continue }
            if (c == "(" && substr(t, i + 1, 1) == "*") {
                i += 2; while (i <= n && substr(t, i, 2) != "*)") i++; i += 2; s = s " "; continue }
            if (c == "\047") { i++; while (i <= n && substr(t, i, 1) != "\047") i++; i++; s = s " "; continue }
            s = s c; i++
        }
        s = tolower(s); gsub(/[^a-z0-9_;,]+/, " ", s); gsub(/;/, " ; ", s); gsub(/,/, " , ", s)
        m = split(s, w, " ")
        # after a uses clause only a keyword may come; a name means another
        # {$IFDEF} branch'"'"'s list ("uses {$IFDEF X} a; {$ELSE} b; {$ENDIF}")
        split("const type var label procedure function begin interface " \
              "implementation uses constructor destructor end", kw, " ")
        for (j in kw) iskw[kw[j]] = 1
        for (k = 1; k <= m; k++)
            if (w[k] == "uses") {
                more = 1
                while (more) {
                    for (k++; k <= m && w[k] != ";"; k++)
                        if (w[k] != ",") print w[k]
                    more = k < m && !(w[k + 1] in iskw) && w[k + 1] ~ /^[a-z_]/
                }
            }
    }' "$1"
}
# NAME.pas, any case, beside the program, in units there, or in pascal/units
findunit() {
    local d f
    for d in "$SRCDIR" "$SRCDIR/units" "$P/units"; do
        [ -d "$d" ] || continue
        f="$(find "$d" -maxdepth 1 -iname "$1.pas" | head -1)"
        if [ -n "$f" ]; then echo "$f"; return; fi
    done
    # none: the uses may be in a branch {$IFDEF} passes over, which this
    # script does not follow; p7 does, and says so if it is used (the
    # PC's own, Graph and Overlay among them, by name)
    echo ""
}
SRCDIR="$(cd "$(dirname "$SRC")" && pwd)"
# the units, dependencies first: ORDER; each one's file and the units it
# needs, kept in $WORK/u (bash 3 has no associative arrays)
ORDER=()
mkdir -p "$WORK/u"
visit() {
    local u="$1" v
    [ -f "$WORK/u/$u.done" ] && return
    if [ -f "$WORK/u/$u.busy" ]; then
        echo "$ME: units use each other: $u" >&2; exit 1
    fi
    : > "$WORK/u/$u.busy"
    findunit "$u" > "$WORK/u/$u.file"
    : > "$WORK/u/$u.deps"
    if [ -z "$(cat "$WORK/u/$u.file")" ]; then
        : > "$WORK/u/$u.done"           # not found: p7 judges
        return
    fi
    expand "$(cat "$WORK/u/$u.file")" > "$WORK/u/$u.src"
    for v in $(usesof "$WORK/u/$u.src"); do
        visit "$v"
        { echo "$v"; cat "$WORK/u/$v.deps"; } >> "$WORK/u/$u.deps"
    done
    : > "$WORK/u/$u.done"
    ORDER+=("$u")
}
# a Turbo text with the files it includes ({$I name}) in their places,
# each between {$INCTEXT name} and {$INCEND line name}, by which p7 knows
# whose lines they are.  A name is looked for beside the file that
# includes it and beside the program, any case, .pas if it has no
# extension.  One not found is left for p7 to refuse: it may be in a
# branch {$IFDEF} passes over.  A text is read up to its ^Z, as TP reads
# one (and FPC's text input would take the ^Z for the end of p7's whole
# stream).
expand() {
    LC_ALL=C awk -v file="$1" -v srcdir="$SRCDIR" -v me="$ME" '
    function die(m) { print me ": " m > "/dev/stderr"; exit 1 }
    function text(f,   s, rs) {
        rs = RS; RS = "\032"; s = ""
        getline s < f
        close(f); RS = rs
        return s
    }
    function look(d, n,   p, c, f) {
        if (match(n, /.*\//)) {
            p = substr(n, 1, RLENGTH); n = substr(n, RLENGTH + 1)
            d = substr(p, 1, 1) == "/" ? p : d "/" p
        }
        gsub(q, q "\\" q q, d)
        c = "find " q d q " -maxdepth 1 -type f -iname " q n q " 2>/dev/null | head -1"
        f = ""; c | getline f; close(c)
        return f
    }
    function dirof(f) { return match(f, /.*\//) ? substr(f, 1, RLENGTH) "." : "." }
    # text f, included as name by line up of the file upname
    function put(f, name, depth,   t, L, n, i, s, a, c, m, inc, g, rest, e) {
        if (depth > 15) die("include files nested too deeply: " name)
        t = text(f)
        if (t !~ /\$[iI][ \t]/) { state = open_at_end(t); printf "%s", t; return t ~ /\n$/ }
        n = split(t, L, "\n"); state = 0
        for (i = 1; i <= n; i++) {
            s = L[i]
            while (s != "") {
                if (state == 1) {
                    if (!(a = index(s, "}"))) { printf "%s", s; break }
                    printf "%s", substr(s, 1, a); s = substr(s, a + 1); state = 0; continue
                }
                if (state == 2) {
                    if (!(a = index(s, "*)"))) { printf "%s", s; break }
                    printf "%s", substr(s, 1, a + 1); s = substr(s, a + 2); state = 0; continue
                }
                if (!match(s, /[{\047]|\(\*/)) { printf "%s", s; break }
                printf "%s", substr(s, 1, RSTART - 1); s = substr(s, RSTART)
                c = substr(s, 1, 1)
                if (c == "\047") {
                    a = index(substr(s, 2), "\047")
                    if (!a) { printf "%s", s; break }
                    printf "%s", substr(s, 1, a + 1); s = substr(s, a + 2); continue
                }
                m = c == "{" ? 1 : 2
                rest = substr(s, m + 1)
                if (match(rest, /^\$[iI][ \t]+/)) {
                    rest = substr(rest, RLENGTH + 1)
                    e = index(rest, m == 1 ? "}" : "*)")
                    inc = e ? substr(rest, 1, e - 1) : ""
                    sub(/[ \t\r].*/, "", inc)
                    g = inc; gsub(/\\/, "/", g); sub(/^[A-Za-z]:/, "", g)
                    f2[depth] = ""
                    if (g != "" && g !~ /[\047*?\[\]]/) {
                        if (g !~ /\.[^\/]*$/) g = g ".pas"
                        f2[depth] = look(dirof(f), g)
                        if (f2[depth] == "") f2[depth] = look(srcdir, g)
                    }
                    if (f2[depth] != "") {
                        printf "{$INCTEXT %s}\n", inc
                        if (!put(f2[depth], inc, depth + 1)) printf "\n"
                        if (state) die(inc ": a comment is not closed at the end of the file")
                        printf "{$INCEND %d %s}", i, name
                        s = substr(rest, e + m); continue
                    }
                }
                printf "%s", substr(s, 1, m); s = substr(s, m + 1); state = m
            }
            if (i < n) printf "\n"
        }
        return t ~ /\n$/
    }
    # whether t ends in a comment
    function open_at_end(t,   c, a, b) {
        while (match(t, /[{\047]|\(\*/)) {
            c = substr(t, RSTART, 1); t = substr(t, RSTART + (c == "(" ? 2 : 1))
            if (c == "\047") {          # a string ends with its line
                a = index(t, "\047"); b = index(t, "\n")
                if (b && (!a || b < a)) a = b
                if (!a) return 0
                t = substr(t, a + 1)
            } else {
                a = index(t, c == "{" ? "}" : "*)")
                if (!a) return 1
                t = substr(t, a + (c == "{" ? 1 : 2))
            }
        }
        return 0
    }
    BEGIN { q = "\047"; put(file, "", 0) }'
}
# p7's one text: the units named (in ORDER's order), then the main text
stream() {
    local main="$1" out="$2" u; shift 2
    if [ "$ULIB" = 1 ]; then
        # the units found by name, in the library
        { printf '{$MODE TURBO}{$UNITLIB}{$MAINTEXT}\n'; cat "$main"; } > "$out"
        return
    fi
    {
        printf '{$MODE TURBO}\n'
        for u in "${ORDER[@]}"; do
            case " $* " in *" $u "*) ;; *) continue ;; esac
            printf '{$UNITTEXT %s}\n' "$u"
            cat "$WORK/u/$u.src"; echo
        done
        printf '{$MAINTEXT}\n'
        cat "$main"
    } > "$out"
}
UOBJS=()
if [ "$ULIB" = 1 ]; then
    # the library: every .pas in the unit directories, the first of a
    # name taken, as findunit takes it
    : > "$WORK/ulib.txt"
    : > "$WORK/ulib.names"
    for d in "$SRCDIR" "$SRCDIR/units" "$P/units"; do
        [ -d "$d" ] || continue
        for f in "$d"/*.[pP][aA][sS]; do
            [ -f "$f" ] || continue
            n="$(basename "$f" | sed 's/\.[pP][aA][sS]$//' | tr A-Z a-z)"
            grep -qx "$n" "$WORK/ulib.names" && continue
            echo "$n" >> "$WORK/ulib.names"
            { printf '\034%s\n' "$n"; expand "$f"; echo; } >> "$WORK/ulib.txt"
        done
    done
fi
if [ $TP = 1 ]; then
    expand "$SRC" > "$WORK/main.src"
    SRC="$WORK/main.src"
    for u in $(usesof "$SRC"); do visit "$u"; done
fi
if [ ${#ORDER[@]} -gt 0 ]; then
    for u in "${ORDER[@]}"; do
        stream "$WORK/u/$u.src" "$WORK/u_$u.pas" \
            $(sort -u "$WORK/u/$u.deps")
        what="unit $u ($(cat "$WORK/u/$u.file"))"
        p7 "$WORK/u_$u.pas" "$WORK/u_$u.s"
        what=""
        UOBJS+=("$WORK/u_$u.s32o")
    done
    stream "$SRC" "$WORK/turbo.pas" "${ORDER[@]}"
    SRC="$WORK/turbo.pas"
elif [ $TP = 1 ]; then
    { printf '{$MODE TURBO}'; cat "$SRC"; } > "$WORK/turbo.pas"
    SRC="$WORK/turbo.pas"
fi
p7 "$SRC" "$WORK/prog.s"
if [ $ONLY = 1 ]; then
    cp "$WORK/prog.s32o" "$OUTX"
    exit 0
fi
objs=()
i=0
for u in "$@"; do
    i=$((i + 1))
    what="segment $u"
    p7 "$u" "$WORK/unit$i.s"
    objs+=("$WORK/unit$i.s32o")
done
"$S32_LD" --mmio 64K --stack-size 64M --heap-size "$HEAP" -o "$OUTX" \
    "$S32_RT/crt0.s32o" "$WORK/prog.s32o" ${objs[@]+"${objs[@]}"} \
    ${UOBJS[@]+"${UOBJS[@]}"} \
    "$P7RT" "$S32_RT/libm.s32a" "$S32_RT/libc_mmio.s32a" "$S32_RT/libs32.s32a"
