#!/usr/bin/env python3
"""gen-share.py SEED [N] -- N groups of paragraphs on stdout whose PERFORMs
share exits, and on stderr the lines the program must print.

PERFORM b THRU x with PERFORM a THRU x inside it: two ranges under way with
one exit.  The standard leaves it undefined (2023 14.9.28.4 rule 11); Micro
Focus and GnuCOBOL return from the innermost first, then from the outer, and
so does this runtime (cobol ISSUES-194).  Paragraphs say their names, PERFORM
ranges beginning before or after them, once or some TIMES, and GO TO others.
A group is drawn again when it performs a range that is under way, or reaches
the exit of a range other than the innermost (gen-perf.py has those: there
the answer is this runtime's own ruling), or runs out of its paragraphs.
"""
import random
import sys

seed, count = int(sys.argv[1]), int(sys.argv[2]) if len(sys.argv) > 2 else 20
r = random.Random(seed * 6007 + 11)
main, paras, ref = [], [], []


class Again(Exception): pass


def run(body, frames, out, a, b):
    """PERFORM a THRU b of the model"""
    if (a, b) in frames or len(frames) > 12: raise Again
    frames.append((a, b)); p = a
    while True:
        if p >= len(body) or len(out) > 60: raise Again
        out.append("p%d" % p); goto = None
        for op in body[p]:
            if op[0] == "perform":
                for _ in range(op[3]): run(body, frames, out, op[1], op[2])
                out.append("p%d+" % p)
            else: goto = op[1]
        if goto is not None: p = goto; continue
        if p == b: frames.pop(); return
        if any(f[1] == p for f in frames): raise Again
        p += 1


def group(g):
    n = r.randint(3, 7); ends = r.sample(range(1, n), r.randint(1, 2)); body = []
    def rng(): b = r.choice(ends); return r.randint(0, b), b
    for p in range(n):
        ops = []
        for _ in range(r.choice([0, 1, 1, 2])): ops.append(("perform",) + rng() + (r.choice([1, 1, 1, 2]),))
        if r.random() < .3: ops.append(("goto", r.randrange(n)))
        body.append(ops if p not in ends or r.random() < .4 else [])
    out = []; a, b = rng(); run(body, [], out, a, b)
    if r.random() < .8 and not any(x.endswith("+") for x in out): raise Again       # (mostly groups that nest)
    name = lambda p: "g%d-p%d" % (g, p)
    thru = lambda a, b: name(a) + (" thru " + name(b) if a != b or r.random() < .3 else "")
    main.append("    perform %s display \"back %d\"" % (thru(a, b), g))
    for p, ops in enumerate(body):
        paras.append(name(p) + "."); paras.append("    display \"g%d p%d\"" % (g, p))
        for op in ops:
            if op[0] == "perform":
                paras.append("    perform %s%s" % (thru(op[1], op[2]), " %d times" % op[3] if op[3] > 1 else ""))
                paras.append("    display \"g%d p%d+\"" % (g, p))
            else: paras.append("    go to %s" % name(op[1]))
        paras[-1] += "."
    ref.extend("g%d %s" % (g, x) for x in out); ref.append("back %d" % g)


for g in range(count):
    while True:
        try: group(g); break
        except Again: pass
print("\n".join(["identification division.", "program-id. gshare%d." % seed, "procedure division.", "main1."] + main + ["    stop run."] + paras))
sys.stderr.write("".join(x + "\n" for x in ref))
