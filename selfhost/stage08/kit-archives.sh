#!/bin/bash
# kit-archives.sh LIBDIR OUTDIR [AR...]: the kit's two archives from stage08's
# lib/ -- libm.s32a, the math library (musl's m_* and complex mc_*, the
# square roots, <fenv.h>, CORDIC, the complex multiply and divide), and
# libc.s32a, everything else but crt0.s32o.  A program links them in that
# order, libm ahead of libc, whose errno it sets; nothing in libc calls into
# libm.  The clang runtime splits the same way (runtime/Makefile, LIBM_OBJS).
# AR is the archiver, words and all (an emulator and s32-ar.s32x will do);
# s32-ar by default.  Used by scripts/build-kit.sh, Dockerfile.selfhost and
# sbc/tests/run-kit.sh.
set -e
LIB="$1"; OUT="$2"; shift 2 || true; AR=("$@"); [ ${#AR[@]} -gt 0 ] || AR=(s32-ar)
[ -d "$LIB" ] && [ -d "$OUT" ] || { echo "usage: kit-archives.sh LIBDIR OUTDIR [AR...]" >&2; exit 2; }
m=(); c=()
for o in "$LIB"/*.s32o; do
    case "$(basename "$o")" in
        crt0.s32o) ;;
        m_*|mc_*|math_hw.s32o|fenv.s32o|math_cordic.s32o|complex_rt.s32o) m+=("$o") ;;
        *) c+=("$o") ;;
    esac
done
rm -f "$OUT/libm.s32a" "$OUT/libc.s32a"
"${AR[@]}" rc "$OUT/libm.s32a" "${m[@]}" >/dev/null
"${AR[@]}" rc "$OUT/libc.s32a" "${c[@]}" >/dev/null
