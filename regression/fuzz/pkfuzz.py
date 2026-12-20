#!/usr/bin/env python3
"""pkfuzz.py -- structures and unions under #pragma pack, stage08 against clang.

Each seed makes one program of two to six structures and unions, each
under a #pragma pack of its own -- pack(n), pack(), push and pop, or the
value left by the one before -- with members of every integer type,
floating point, arrays, pointers, _Alignas, earlier aggregates, and
bit-fields of char, short, int and _Bool, named and unnamed, `:0` among
them.  It prints each aggregate's size, alignment and offsets; the bytes
a store to each member leaves in a zeroed object and in one of all ones;
the value of each member read from a byte pattern; bit-fields through
+=, ^=, ++ and --; a copy passed and returned by value; and the bytes of
a global with designated initializers and of a global array.  Under any
#pragma pack clang puts a bit-field at the next free bit, across any
byte boundary, so a 32-bit field can lie in five bytes: stage08 reads
and writes such a field as four bytes and one (selfhost ISSUES-147).

The program has no undefined behaviour: signed arithmetic is done in
unsigned, and a union is read only through the member it was given.

    pkfuzz.py run  [-n N] [-s FIRST] [-j JOBS] [--cc CC] [--keep DIR]
    pkfuzz.py show SEED

Building, running and the host-compiler tie-break are cfuzz.py's (its
check()): clang at -O2 and -Os, with the machine verifier, the oracle.
Environment: KIT and LLVM, as for cfuzz.py.
"""
import argparse
import os
import random
import sys
from concurrent.futures import ThreadPoolExecutor

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cfuzz  # noqa: E402

INTS = [("char", 1, True), ("signed char", 1, True), ("unsigned char", 1, False),
        ("short", 2, True), ("unsigned short", 2, False), ("int", 4, True),
        ("unsigned", 4, False), ("long", 4, True), ("long long", 8, True),
        ("unsigned long long", 8, False)]
BFT = [("char", 1, True), ("signed char", 1, True), ("unsigned char", 1, False),
       ("short", 2, True), ("unsigned short", 2, False), ("int", 4, True),
       ("unsigned", 4, False), ("_Bool", 1, False)]


class Agg:
    def __init__(self, name, union):
        self.name = name
        self.union = union
        self.members = []   # (kind, declaration, name, detail)


def members(r, a, aggs):
    n = 0
    for _ in range(r.randint(1, 9)):
        k = r.random()
        nm = "m%d" % n
        n += 1
        if k < 0.35:
            t, sz, sg = r.choice(BFT)
            w = 1 if t == "_Bool" else r.randint(1, sz * 8)
            if r.random() < 0.15:
                w = r.randint(0, 1 if t == "_Bool" else sz * 8)
                a.members.append(("pad", "%s : %d;" % (t, w), None, None))
            else:
                a.members.append(("bf", "%s %s : %d;" % (t, nm, w), nm, (t, w, sg)))
        elif k < 0.7:
            t, sz, sg = r.choice(INTS)
            al = r.choice([2, 4, 8, 16]) if r.random() < 0.1 else 0
            spec = "_Alignas(%d) " % al if al >= sz else ""
            a.members.append(("int", "%s%s %s;" % (spec, t, nm), nm, (t, sz, sg)))
        elif k < 0.8:
            t = r.choice(["float", "double"])
            a.members.append(("flt", "%s %s;" % (t, nm), nm, t))
        elif k < 0.87:
            t, sz, sg = r.choice(INTS)
            a.members.append(("arr", "%s %s[%d];" % (t, nm, r.randint(1, 3)), nm, None))
        elif k < 0.92:
            a.members.append(("ptr", "void *%s;" % nm, nm, None))
        elif aggs:
            b = r.choice(aggs)
            kw = "union" if b.union else "struct"
            a.members.append(("agg", "%s %s %s;" % (kw, b.name, nm), nm, b))
        else:
            a.members.append(("int", "char %s;" % nm, nm, ("char", 1, True)))
    if not any(m[0] != "pad" for m in a.members):
        a.members.append(("int", "int mz;", "mz", ("int", 4, True)))


def value(r, m):
    if m[0] == "bf":
        t, w, sg = m[3]
        if t == "_Bool":
            return str(r.randint(0, 1))
        if sg:
            return str(r.randint(-(1 << (w - 1)), (1 << (w - 1)) - 1))
        return "%du" % r.randint(0, (1 << w) - 1)
    if m[0] == "int":
        t, sz, sg = m[3]
        bits = sz * 8
        if not sg:
            return "%d%s" % (r.randint(0, (1 << bits) - 1), "ULL" if sz == 8 else "u")
        v = r.randint(-(1 << (bits - 1)), (1 << (bits - 1)) - 1)
        if sz == 8:
            return "(%dLL)" % v if v != -(1 << 63) else "(-9223372036854775807LL-1)"
        return "(%s)%d" % (t, v) if v != -(1 << 31) else "(-2147483647-1)"
    if m[0] == "flt":
        return r.choice(["1.5", "-2.25", "1e10", "0.1"])
    return None


def wide_signed(m):
    """a member whose ++ could overflow: signed, as wide as int or wider"""
    if m[0] == "bf":
        return m[3][2] and m[3][1] >= 32
    return m[3][2] and m[3][1] >= 4


def make(seed):
    r = random.Random(seed)
    aggs = []
    out = ["#include <stdio.h>", "#include <string.h>", "#include <stddef.h>", ""]
    for i in range(r.randint(2, 6)):
        a = Agg("S%d" % i, r.random() < 0.2)
        mode = r.choice([None, 1, 1, 2, 2, 4, 8, 16, "push1", "push2", "keep"])
        post = []
        if mode is None:
            out.append("#pragma pack()")
        elif mode in ("push1", "push2"):
            out.append("#pragma pack(push, %s)" % mode[-1])
            post.append("#pragma pack(pop)")
        elif mode != "keep":
            out.append("#pragma pack(%d)" % mode)
        members(r, a, aggs)
        out.append("%s %s {" % ("union" if a.union else "struct", a.name))
        out += ["    " + m[1] for m in a.members]
        out.append("};")
        out += post
        aggs.append(a)
    out += ["#pragma pack()", "",
            "static void dump(const char *t, const void *p, unsigned n) {",
            "    const unsigned char *b = p; unsigned i;",
            "    printf(\"%s:\", t);",
            "    for (i = 0; i < n; i++) printf(\" %02x\", b[i]);",
            "    printf(\"\\n\");",
            "}"]
    inits = {}
    for a in aggs:
        T = "%s %s" % ("union" if a.union else "struct", a.name)
        il = []
        for m in a.members:
            v = value(r, m)
            if v is not None and not (a.union and il):
                il.append((m[2], v))
        inits[a.name] = il
        out.append("%s g_%s = { %s };" % (T, a.name, ", ".join(".%s = %s" % x for x in il)))
        out.append("%s ga_%s[3];" % (T, a.name))
        out.append("static %s pass_%s(%s s) {" % (T, a.name, T))
        for m in a.members:
            if m[0] in ("bf", "int"):
                out.append("    s.%s += 1u;" % m[2])
                break
        out += ["    return s;", "}"]
    out.append("int main(void) {")
    for a in aggs:
        T = "%s %s" % ("union" if a.union else "struct", a.name)
        nm = a.name
        out.append("    { %s v; %s w; unsigned char pat[sizeof(%s)]; unsigned i;" % (T, T, T))
        out.append("      printf(\"%s size %%u align %%u\\n\", (unsigned)sizeof(%s), (unsigned)_Alignof(%s));"
                   % (nm, T, T))
        for m in a.members:
            if m[0] in ("int", "flt", "arr", "ptr", "agg"):
                out.append("      printf(\" off %s %%u\\n\", (unsigned)offsetof(%s, %s));" % (m[2], T, m[2]))
        for m in a.members:
            if m[0] in ("bf", "int", "flt"):
                v = value(r, m)
                for fill, tag in ((0, ""), (255, "~")):
                    out.append("      memset(&v, %d, sizeof v); v.%s = %s; dump(\"%s.%s%s\", &v, sizeof v);"
                               % (fill, m[2], v, nm, m[2], tag))
        out.append("      for (i = 0; i < sizeof pat; i++) pat[i] = (unsigned char)(i * 37 + 11);")
        out.append("      memcpy(&v, pat, sizeof v);")
        for m in a.members:
            if m[0] in ("bf", "int"):
                out.append("      printf(\" read %s %%lld\\n\", (long long)v.%s);" % (m[2], m[2]))
        for m in a.members:
            if m[0] == "bf" and m[3][0] != "_Bool":
                f = m[2]
                if wide_signed(m):
                    out.append("      v.%s += 3u; v.%s ^= 5; printf(\" op %s %%lld\\n\", (long long)v.%s);"
                               % (f, f, f, f))
                else:
                    out.append("      v.%s += 3u; v.%s ^= 5; printf(\" op %s %%lld %%lld\\n\", "
                               "(long long)v.%s++, (long long)--v.%s);" % (f, f, f, f, f))
        out.append("      dump(\"%s.ops\", &v, sizeof v);" % nm)
        out.append("      w = pass_%s(v);" % nm)
        for m in a.members:
            if m[0] in ("bf", "int"):
                out.append("      printf(\" pass %s %%lld\\n\", (long long)w.%s);" % (m[2], m[2]))
        out.append("      dump(\"g_%s\", &g_%s, sizeof g_%s);" % (nm, nm, nm))
        for m in a.members:
            if m[0] == "bf":
                out.append("      ga_%s[1].%s = -1; ga_%s[2].%s = 1;" % (nm, m[2], nm, m[2]))
        out.append("      dump(\"ga_%s\", ga_%s, sizeof ga_%s);" % (nm, nm, nm))
        out.append("      { %s l = { %s };" % (T, ", ".join(".%s = %s" % x for x in inits[nm])))
        given = [x[0] for x in inits[nm]]
        for m in a.members:
            if m[0] in ("bf", "int") and (not a.union or m[2] in given):
                out.append("        printf(\" local %s %%lld\\n\", (long long)l.%s);" % (m[2], m[2]))
        out += ["      }", "    }"]
    out += ["    return 0;", "}"]
    return "\n".join(out) + "\n"


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('cmd', choices=['run', 'show'])
    ap.add_argument('seed', nargs='?', type=int)
    ap.add_argument('-n', type=int, default=500)
    ap.add_argument('-s', type=int, default=1)
    ap.add_argument('-j', type=int, default=os.cpu_count() or 4)
    ap.add_argument('--cc', default=cfuzz.CC08)
    ap.add_argument('--keep', default=os.path.join(cfuzz.ROOT, 'regression/results-fuzz/pack'))
    a = ap.parse_args()
    if a.cmd == 'show':
        sys.stdout.write(make(a.seed))
        return 0
    os.makedirs(a.keep, exist_ok=True)
    seeds = range(a.s, a.s + a.n)
    tally = {}
    bad = []

    def one(seed):
        return seed, cfuzz.check(make(seed), a.cc)
    with ThreadPoolExecutor(a.j) as ex:
        for seed, (kind, detail) in ex.map(one, seeds):
            tally[kind] = tally.get(kind, 0) + 1
            if kind not in ('ok', 'skip'):
                bad.append(seed)
                open(os.path.join(a.keep, 'seed-%d.c' % seed), 'w').write(make(seed))
                open(os.path.join(a.keep, 'seed-%d.txt' % seed), 'w').write(kind + '\n' + detail + '\n')
                print('seed %d: %s' % (seed, kind), flush=True)
    print('pkfuzz: %d programs: %s' % (len(seeds), ', '.join('%s %d' % kv for kv in sorted(tally.items()))))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
