#!/usr/bin/env python3
"""crossfuzz: cfuzz's random C through cc-a64 and cc-x64, held to the host.

cfuzz tests stage08's SLOW-32 back end.  The native cross-compilers
(selfhost/stage08-cross-a64, -x64) share its front end but have allocators,
instruction selection and address folds of their own, and they build the
self-hosted DBT and emulator.  Their tests are some thirty small programs;
the first run of this (2026-12-22) had 79 of 400 programs wrong on cc-a64,
the Fibonacci loop `t = a + b; a = b; b = t` among the shapes.

A program is cfuzz's own (deterministic, no undefined behaviour, and the
same answer where int is 32 bits whatever long is), compiled here by the
host's cc and by the cross-compiler; the ELF files run in one batch, on
this machine if it is Linux of that architecture and in podman if not
(CROSSFUZZ_IMAGE names the image, any with a shell and timeout; an arm64
podman machine runs x86-64 files too).

  crossfuzz.py run  [-a a64|x64|both] [-n 200] [-s 1] [--profile wide|narrow|odd|both (all three)]
  crossfuzz.py file FILE.c ... [-a a64|x64|both]
  crossfuzz.py reduce SEED [-a a64|x64] [--profile wide|narrow|odd] [-o OUT.c]

Failing programs are kept in regression/results-crossfuzz.  Exit status 1
if any program differs, 2 if something needed is missing.  400 programs
take about 20 seconds (M5 Max).
"""
import argparse, concurrent.futures as cf, itertools, os, platform, shutil
import subprocess, sys, tempfile, time

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, HERE)
import cfuzz

IMAGE = os.environ.get('CROSSFUZZ_IMAGE', 'localhost/slow32:emulator')
MACHINE = {'a64': ('aarch64', 'arm64'), 'x64': ('x86_64', 'AMD64')}
KEEP = os.path.join(ROOT, 'regression', 'results-crossfuzz')

serial = itertools.count()


def die(msg):
    print('crossfuzz: ' + msg, file=sys.stderr)
    sys.exit(2)


def sh(cmd, timeout=60):
    try:
        p = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                           stdin=subprocess.DEVNULL, timeout=timeout)
        return p.returncode, p.stdout.decode('latin1')
    except subprocess.TimeoutExpired:
        return 124, ''


class Target:
    """One cross-compiler, and somewhere to run what it makes."""

    def __init__(self, arch, work):
        self.arch, self.work = arch, work
        self.dir = os.path.join(ROOT, 'selfhost', 'stage08-cross-' + arch)
        self.out = os.path.join(self.dir, 'out')
        need = ['out/cc-' + arch, 'out/ld-' + arch, 'out/crt0.o', 'out/libc_%s.a' % arch]
        rc, o = sh(['make', '-C', self.dir] + need, 600)
        if rc:
            die('cannot build cc-%s:\n%s' % (arch, o[-2000:]))
        self.native = platform.system() == 'Linux' and platform.machine() in MACHINE[arch]
        if not self.native and sh(['podman', 'image', 'exists', IMAGE])[0]:
            die('no podman image %s to run %s programs in' % (IMAGE, arch))

    def build(self, f):
        """f.c to f.elf; '' or what went wrong"""
        rc, o = sh([self.out + '/cc-' + self.arch, '-I' + ROOT + '/selfhost/cross-include',
                    '-I' + ROOT + '/selfhost/stage08/include', '-c', f + '.c', '-o', f + '.o'])
        if rc:
            return 'cc-%s: %s' % (self.arch, o[-300:].strip() or 'exit %d' % rc)
        rc, o = sh([self.out + '/ld-' + self.arch, '-o', f + '.elf', self.out + '/crt0.o',
                    f + '.o', self.out + '/libc_%s.a' % self.arch])
        return 'ld-%s: %s' % (self.arch, o[-300:].strip()) if rc else ''

    def run(self, names, secs=20):
        """run work/NAME.elf for each; {name: (status, output)}"""
        if not names:
            return {}
        # a new name each time: podman's machine may still see the old file
        batch = 'batch%d' % next(serial)
        with open(self.work + '/' + batch, 'w') as g:
            g.write(''.join(n + '\n' for n in names))
        with open(self.work + '/one.sh', 'w') as g:
            g.write('timeout %d ./$1.elf > $1.got 2>&1 < /dev/null; echo $? > $1.rc\n' % secs)
        script = 'cd %s && xargs -P %d -n 1 sh ./one.sh < ' + batch
        limit = 60 + secs * len(names)
        if self.native:
            rc, o = sh(['sh', '-c', script % (self.work, os.cpu_count() or 4)], limit)
        else:
            rc, o = sh(['podman', 'run', '--rm', '--init', '--network=none', '-v',
                        self.work + ':/w', IMAGE, 'sh', '-c', script % ('/w', 6)], limit)
        res = {}
        for n in names:
            try:
                with open('%s/%s.rc' % (self.work, n)) as g:
                    st = int(g.read())
                with open('%s/%s.got' % (self.work, n), encoding='latin1') as g:
                    res[n] = (st, g.read())
            except (OSError, ValueError):
                res[n] = (None, '')
        if all(r[0] is None for r in res.values()):
            die('nothing ran: ' + o[-500:])
        return res


def judge(tgt, texts, jobs, keep=None):
    """Each text's verdict: ok, differ, crash, loop, build (the compiler
    refused it) or host (no answer to hold it to), and a word of detail."""
    names = ['%s%d' % (tgt.arch, next(serial)) for _ in texts]

    def one(nt):
        n, t = nt
        f = os.path.join(tgt.work, n)
        with open(f + '.c', 'w') as g:
            g.write(t)
        # -frounding-math: gcc makes 0.0 - (double)n into -(double)n, which is
        # -0 for n = 0, unless told that rounding matters
        if sh(['cc', '-O1', '-w', '-ffp-contract=off', '-frounding-math', f + '.c', '-o', f + '.host'])[0]:
            return ('host', 'cc refused it'), ''
        rc, want = sh([f + '.host'], 20)
        if rc < 0 or rc == 124:
            return ('host', 'exit %d' % rc), ''
        bad = tgt.build(f)
        return (('build', bad) if bad else None), (rc, want)

    with cf.ThreadPoolExecutor(jobs) as ex:
        built = list(ex.map(one, zip(names, texts)))
    ran = tgt.run([n for n, b in zip(names, built) if b[0] is None])
    out = []
    for n, (v, want) in zip(names, built):
        if v is None:
            rc, got = ran[n]
            wrc, want = want
            v = (('host', 'did not run') if rc is None else
                 ('loop', '') if rc == 124 else
                 ('crash' if rc > 128 and not wrc else 'differ', 'exit %d, not %d' % (rc, wrc)) if rc != wrc else
                 ('ok', '') if got == want else
                 ('differ', next('%s | %s' % p for p in itertools.zip_longest(
                     want.splitlines(), got.splitlines(), fillvalue='') if p[0] != p[1])
                  if want.splitlines() != got.splitlines() else 'line ends'))
        out.append(v)
        for e in ('.c', '.host', '.o', '.elf', '.got', '.rc'):
            try:
                os.remove(os.path.join(tgt.work, n + e))
            except OSError:
                pass
    return out


def cmd_run(a, work):
    bad = 0
    for arch in (['a64', 'x64'] if a.arch == 'both' else [a.arch]):
        tgt = Target(arch, work)
        for prof in (cfuzz.PROFILES if a.profile == 'both' else [a.profile]):
            cfuzz.PROFILE = prof
            t0, tally = time.time(), {}
            for s in range(a.s, a.s + a.n, 200):
                seeds = list(range(s, min(s + 200, a.s + a.n)))
                texts = [cfuzz.render(*cfuzz.make(x)) for x in seeds]
                for seed, text, (v, why) in zip(seeds, texts, judge(tgt, texts, a.j)):
                    tally[v] = tally.get(v, 0) + 1
                    if v == 'ok':
                        continue
                    print('%s %s seed %d: %s %s' % (arch, prof, seed, v, why), flush=True)
                    os.makedirs(KEEP, exist_ok=True)
                    with open('%s/%s-%s-%d.c' % (KEEP, arch, prof, seed), 'w') as g:
                        g.write(text)
            b = a.n - tally.get('ok', 0)
            bad += b
            print('cc-%s %s: %d programs, %d bad (%s) in %.0f s' % (
                arch, prof, a.n, b, ', '.join('%s %d' % x for x in sorted(tally.items())),
                time.time() - t0), flush=True)
    return 1 if bad else 0


def cmd_file(a, work):
    bad = 0
    texts = []
    for f in a.what:
        with open(f) as g:
            texts.append(g.read())
    for arch in (['a64', 'x64'] if a.arch == 'both' else [a.arch]):
        for f, v in zip(a.what, judge(Target(arch, work), texts, a.j)):
            print(arch, os.path.basename(f) + ':', *v)
            bad += v[0] != 'ok'
    return 1 if bad else 0


def cmd_reduce(a, work):
    a.what = a.what[0]
    tgt = Target(a.arch, work)
    cfuzz.PROFILE = 'wide' if a.profile == 'both' else a.profile
    fns, calls = cfuzz.make(int(a.what))

    def kinds(ps):
        return [v[0] for v in judge(tgt, [cfuzz.render(*p) for p in ps], a.j)]

    want = kinds([(fns, calls)])[0]
    if want in ('ok', 'host'):
        print('seed %s: %s' % (a.what, want))
        return 1
    print('seed %s: %s, %d bytes' % (a.what, want, len(cfuzz.render(fns, calls))), flush=True)
    one = [(fns, [c]) for c in calls]
    hit = [p for p, k in zip(one, kinds(one)) if k == want]
    if hit:
        fns, calls = hit[0]
    i = 0
    while i < len(fns):         # functions nothing calls any more
        p = (fns[:i] + fns[i + 1:], calls)
        if kinds([p])[0] == want:
            fns = p[0]
        else:
            i += 1
    t0 = time.time()
    again = True
    while again and time.time() - t0 < a.t:
        again = False
        size = len(cfuzz.render(fns, calls))
        smaller = (p for p in cfuzz.candidates(fns, calls) if len(cfuzz.render(*p)) < size)
        n = 16
        while time.time() - t0 < a.t:
            batch = list(itertools.islice(smaller, n))
            if not batch:
                break
            hit = [p for p, k in zip(batch, kinds(batch)) if k == want]
            if hit:
                fns, calls = min(hit, key=lambda p: len(cfuzz.render(*p)))
                again = True
                break
            n = min(n * 2, 128)
    out = a.o or os.path.join(KEEP, '%s-%s-%s-small.c' % (a.arch, cfuzz.PROFILE, a.what))
    os.makedirs(os.path.dirname(os.path.abspath(out)), exist_ok=True)
    with open(out, 'w') as g:
        g.write(cfuzz.render(fns, calls))
    print('%s: %d bytes%s' % (out, len(cfuzz.render(fns, calls)),
                              ' (time ran out: -t for more)' if again else ''))
    return 0


def main():
    ap = argparse.ArgumentParser(description='cfuzz programs through cc-a64 and cc-x64')
    ap.add_argument('cmd', choices=['run', 'file', 'reduce'])
    ap.add_argument('what', nargs='*', help='FILE.c ..., or the seed to reduce')
    ap.add_argument('-a', '--arch', choices=['a64', 'x64', 'both'], default=None)
    ap.add_argument('-n', type=int, default=200, help='programs of each profile')
    ap.add_argument('-s', type=int, default=1, help='first seed')
    ap.add_argument('-j', type=int, default=os.cpu_count() or 4)
    ap.add_argument('-t', type=int, default=60, help='seconds to spend reducing')
    ap.add_argument('-o', default=None)
    ap.add_argument('--profile', choices=cfuzz.PROFILES + ('both',), default='both')
    a = ap.parse_args()
    if a.cmd != 'run' and not a.what:
        ap.error(a.cmd + ' needs an argument')
    if a.arch is None:
        a.arch = 'a64' if a.cmd == 'reduce' else 'both'
    if a.cmd == 'reduce' and a.arch == 'both':
        ap.error(a.cmd + ' takes one architecture')
    if not shutil.which('cc'):
        die('no host cc')
    work = tempfile.mkdtemp(prefix='crossfuzz.', dir=os.environ.get('TMPDIR'))
    try:
        return {'run': cmd_run, 'file': cmd_file, 'reduce': cmd_reduce}[a.cmd](a, os.path.realpath(work))
    finally:
        shutil.rmtree(work, ignore_errors=True)


if __name__ == '__main__':
    sys.exit(main())
