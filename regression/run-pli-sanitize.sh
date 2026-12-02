#!/usr/bin/env bash
# pli/'s compiler built with the address and undefined-behaviour sanitizers,
# over every PL/I source at hand, and fails if a sanitizer speaks or the
# compiler dies of a signal.  After a change to pli/src, or to the HIR
# optimizer and back end it takes from fortran/src.
#
#   - pli's own tests, each also under --strict (the refusals too);
#   - Rosetta Code's PL/I where it is (ROSETTA=, default ~/refs/pli/rosetta;
#     not in git, not needed): IBM's dialect, mostly refused, so mostly
#     the paths after a refusal;
#   - Hugh Gleaves's PLI-2000 test programs where they are (PLI2000=,
#     default ~/refs/pli/pli2000/pl1; GPL, not in git, not needed), their
#     DOS end-of-file marks taken out: a G compiler's own bug files;
#   - NFUZZ programs (default 300) from regression/fuzz/pfuzz.py;
#   - damaged copies of the tests: each test with one line taken out and,
#     apart, one line cut short at a seeded column.  A compiler's error
#     paths are where its bad reads live, and no test compares them.
#
# Signed overflow and shifts are left out, as in run-f77-sanitize.sh: the
# HIR optimizer's hashes and folds wrap on purpose.  ~1 min.
set -u
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"; ROOT="$(dirname "$HERE")"
CC="${CC:-cc}"
ROSETTA="${ROSETTA:-$HOME/refs/pli/rosetta}"
PLI2000="${PLI2000:-$HOME/refs/pli/pli2000/pl1}"
NFUZZ="${NFUZZ:-300}"
W="$(mktemp -d "${TMPDIR:-/tmp}/pli-san.XXXXXX")" || exit 2
trap 'rm -rf "${W:?}"' EXIT
"$CC" -O1 -g -w -fsanitize=address,undefined -fno-sanitize=signed-integer-overflow,shift \
      -fno-sanitize-recover=undefined -fno-omit-frame-pointer -I"$ROOT/fortran/src" \
      -o "$W/plisan" "$ROOT/pli/src/pli.c" -lm || { echo "run-pli-sanitize: no sanitizer build with $CC" >&2; exit 2; }

mkdir -p "$W/src"
python3 - "$ROOT" "$ROSETTA" "$NFUZZ" "$W/src" "$PLI2000" > "$W/files" <<'PY' || { echo "run-pli-sanitize: no sources" >&2; exit 2; }
import glob, os, random, sys
root, rosetta, nfuzz, out = sys.argv[1], sys.argv[2], int(sys.argv[3]), sys.argv[4]
tests = sorted(glob.glob(root + '/pli/tests/*/*.pli') + glob.glob(root + '/pli/tests/*/lib/*.pli'))
for f in tests + sorted(glob.glob(rosetta + '/*.pli')):
    print(f)
# PLI-2000's %INCLUDE texts beside its programs, so they are found
p2k = sorted(glob.glob(sys.argv[5] + '/*'))
if p2k:
    os.makedirs(out + '/p2k')
for f in p2k:
    t = open(f, 'rb').read().replace(b'\x1a', b'')
    open(out + '/p2k/' + os.path.basename(f), 'wb').write(t)
    if f.lower().endswith(('.pl1', '.pli')):
        print(out + '/p2k/' + os.path.basename(f))
sys.path.insert(0, root + '/regression/fuzz')
import pfuzz
for seed in range(1, nfuzz + 1):
    p = '%s/fuzz%d.pli' % (out, seed)
    open(p, 'w').write(pfuzz.make(seed, plf=seed % 4 == 0)[0])
    print(p)
for i, f in enumerate(tests):
    lines = open(f, encoding='latin-1').read().split('\n')
    if len(lines) < 3:
        continue
    r = random.Random(i)
    k = r.randrange(len(lines) - 1)
    open('%s/cut%d.pli' % (out, i), 'w', encoding='latin-1').write('\n'.join(lines[:k] + lines[k + 1:]))
    print('%s/cut%d.pli' % (out, i))
    k = r.randrange(len(lines) - 1)
    lines[k] = lines[k][:r.randrange(len(lines[k]) + 1)]
    open('%s/short%d.pli' % (out, i), 'w', encoding='latin-1').write('\n'.join(lines))
    print('%s/short%d.pli' % (out, i))
PY

cat > "$W/one.sh" <<'ONE'
#!/bin/bash
# one.sh W FILE: the sanitizer build on FILE, then under --strict
for s in "" --strict; do
    UBSAN_OPTIONS=print_stacktrace=1 ASAN_OPTIONS=detect_leaks=0 \
        perl -e 'alarm 120; exec @ARGV' "$1/plisan" $s "$2" "$1/out.$$.s" > "$1/err.$$" 2>&1; rc=$?
    if grep -q "AddressSanitizer\|runtime error:" "$1/err.$$"; then
        echo "SANITIZER $s $2: $(grep -m1 "runtime error:\|ERROR: AddressSanitizer" "$1/err.$$" | cut -c1-160)"
        break
    elif [ $rc -gt 1 ]; then echo "DIED($rc) $s $2: $(head -1 "$1/err.$$" | cut -c1-120)"; break; fi
done
rm -f "$1/out.$$.s" "$1/err.$$"
ONE
chmod +x "$W/one.sh"
tr '\n' '\0' < "$W/files" | xargs -0 -P "${JOBS:-6}" -n 1 "$W/one.sh" "$W" > "$W/report" 2>/dev/null
n="$(wc -l < "$W/files" | tr -d ' ')"; bad="$(wc -l < "$W/report" | tr -d ' ')"
head -20 "$W/report"
echo "pli sanitize: $n sources, $bad with a report"
[ "$bad" = 0 ]
