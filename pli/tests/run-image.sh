#!/bin/bash
# run-image.sh -- the pli suite against slow32:pli's installed compiler,
# inside the image with the tree mounted (read-only will do):
#
#   podman run --rm -v ~/slow-32:/src:ro slow32:pli /src/pli/tests/run-image.sh
#
# Every test's expected output is in the tree, PL/I (F)'s and Iron
# Spring's recorded beside it, so nothing outside the image is needed:
# not ~/refs, not TK5.  The last line is run-tests.sh's: "N passed, 0
# failed".
set -u
X="${PLI_HOME:-/opt/slow32/pli}"
B=/opt/slow32/bin
for f in "$X/pli" "$X/libpli.s32o" "$B/slow32asm" "$B/s32-ld" /opt/slow32/lib/crt0.s32o; do
    [ -e "$f" ] || { echo "run-image.sh: no $f -- run this in slow32:pli"; exit 2; }
done
export S32_PLI="$X/pli" S32_LIBPLI="$X/libpli.s32o"
export S32_AS="$B/slow32asm" S32_LD="$B/s32-ld" S32_RT=/opt/slow32/lib
export EMU="${EMU:-$(command -v slow32-dbt)}"
# the statement-number checks build the source tree with the host's C
# compiler (pli370's hooks): not the installed compiler, and the image
# has no C compiler
export PLI_NO_HOST_BUILD=1
exec "$(cd "$(dirname "$0")" && pwd)/run-tests.sh" "$@"
