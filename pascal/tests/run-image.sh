#!/bin/bash
# run-image.sh -- the p7 suite against slow32:p7's installed compiler (the
# self-built p7.s32x), inside the image with the tree mounted (read-only
# will do):
#
#   podman run --rm -v ~/slow-32:/src:ro slow32:p7 /src/pascal/tests/run-image.sh
#
# Every expected output is in the tree (FPC's, Turbo Pascal 5.5's, or
# checked by hand, recorded once), so nothing outside the image is
# needed: not FPC, not dos-monster, not ~/refs.  The image has no
# python3, so the Crt tests, compared as a screen, are skipped and
# counted.  The last line: "p7 tests: N passed, 0 failed, 2 skipped".
set -u
X="${P7_HOME:-/opt/slow32/p7}"
B=/opt/slow32/bin
for f in "$X/p7.s32x" "$X/p7rt.s32o" "$B/slow32asm" "$B/s32-ld" /opt/slow32/lib/crt0.s32o; do
    [ -e "$f" ] || { echo "run-image.sh: no $f -- run this in slow32:p7"; exit 2; }
done
export P7="$X/p7.s32x" P7RT="$X/p7rt.s32o"
export S32_AS="$B/slow32asm" S32_LD="$B/s32-ld" S32_RT=/opt/slow32/lib
export DBT="${DBT:-$(command -v slow32-dbt)}"
export ENGINE="${ENGINE:-$DBT}"
exec "$(cd "$(dirname "$0")" && pwd)/run-tests.sh" "$@"
