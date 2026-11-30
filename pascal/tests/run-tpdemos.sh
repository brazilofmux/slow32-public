#!/bin/bash
# run-tpdemos.sh -- Turbo Pascal 5.5's own object-oriented demo, BREAKOUT
# (five units and the game: Borland's code, 1989), compiled by p7 as it
# comes off the disk, but for the PC's own in SCREEN (below), and played.  The demos are not ours to put in git, so
# they are unpacked from OOPDEMOS.ARC on the TP 5.5 disks with Borland's
# UNPACK.COM under dos-monster: TP55= (default ~/x86/disks/tp55), DM=
# (default ~/x86/dos-monster).  Exit 2 when they are not at hand.
#
# BREAKOUT is built twice: as it is, and with {$DEFINE Test}, its own mode
# in which the paddle follows the ball.  That one is played for a while,
# its output put on an 80 by 25 screen (ansiscreen.py), and the screen must
# hold the game: its title, its balls, a score.
set -uo pipefail
T="$(cd "$(dirname "$0")" && pwd)"
P="$(dirname "$T")"
ROOT="$(dirname "$P")"
TP55="${TP55:-$HOME/x86/disks/tp55}"
DM="${DM:-$HOME/x86/dos-monster}"
ARC="$TP55/Disk2/OOPDEMOS.ARC"
if [ ! -f "$ARC" ] || [ ! -f "$TP55/UNPACK.COM" ] || [ ! -x "$DM" ]; then
    echo "run-tpdemos.sh: needs $ARC, UNPACK.COM and dos-monster"; exit 2
fi
WORK="$(mktemp -d "${TMPDIR:-/tmp}/p7demo.XXXXXX")"
trap 'rm -rf "${WORK:?}"' EXIT
cp "$ARC" "$TP55/UNPACK.COM" "$WORK/"
(cd "$WORK" && "$DM" -V UNPACK.COM OOPDEMOS.ARC > /dev/null 2>&1)
mkdir -p "$WORK/bo"
for f in BOUNDS BREAKOUT BRICKS COUNT SCREEN WALLS; do
    cp "$WORK/$f.PAS" "$WORK/bo/$(echo $f | tr A-Z a-z).pas"
done
# SCREEN's one change: it drives the PC itself, which p7 does not carry
# (docs/plans/swag.md, S2).  SetCursorSpeed writes the keyboard
# controller, Port[$60], for the key repeat rate, and Cursor.GetCursor
# and SetCursor call the BIOS, Intr($10), to hide the cursor.  Those four
# statements are made comments and each Registers a record of the fields
# the methods set; the cursor stays shown.
sed -i.orig -e 's/^\( *\)\(Port\[\$60\] := [^;]*;\)/\1{ \2 }/' \
    -e 's/^\( *\)\(Intr(\$10, Reg);\)/\1{ \2 }/' \
    -e 's/Reg : Registers;/Reg : record AH, BH: Byte; CX: Integer end;/' \
    "$WORK/bo/screen.pas"
[ "$(grep -c '{ Port\[\|{ Intr(' "$WORK/bo/screen.pas")" = 4 ] ||
    { echo "run-tpdemos.sh: SCREEN.PAS not as expected"; exit 1; }
fail=0
if "$P/compile.sh" --tp "$WORK/bo/breakout.pas" "$WORK/breakout.s32x"; then
    echo "ok   breakout compiles as it comes"
else
    echo "FAIL breakout does not compile"; exit 1
fi
{ echo '{$DEFINE Test}'; cat "$WORK/bo/breakout.pas"; } > "$WORK/bo/btest.pas"
"$P/compile.sh" --tp "$WORK/bo/btest.pas" "$WORK/btest.s32x" || exit 1
# n: no to the typematic question; CR: begin
printf 'n\r' | (cd "$WORK" && timeout 20 "$ROOT/tools/dbt/slow32-dbt" btest.s32x) \
    > "$WORK/run.out" 2>/dev/null
python3 "$T/ansiscreen.py" < "$WORK/run.out" > "$WORK/screen.txt"
for want in 'Turbo Breakout' 'Balls: ' 'Score: ' 'ESC to quit'; do
    if grep -q "$want" "$WORK/screen.txt"; then
        echo "ok   the screen has \"$want\""
    else
        echo "FAIL the screen lacks \"$want\""; fail=1
    fi
done
[ $fail = 0 ] && echo "run-tpdemos.sh: BREAKOUT compiles and plays"
exit $fail
