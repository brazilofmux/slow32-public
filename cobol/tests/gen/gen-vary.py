#!/usr/bin/env python3
"""gen-vary.py SEED [N] -- N PERFORM VARYING statements on stdout, and on
stderr the lines the program must print.

One to four items (display, binary, packed, COMP-5), each FROM a
literal, a plain item or another of the items varied, BY a literal of
either sign or an item, UNTIL a condition over any of them; WITH TEST
BEFORE and AFTER; in line and out of line; bodies that change an item or
leave by EXIT PERFORM.  Each body counts its passes and shows the items; the
line after the loop shows them too.  A statement that would not end, or that
takes an item past three digits, is drawn again.

The model is the figures' (X3.23-1985 VI-115 to VI-119; 2023 D.12 and D.14):
every item is set, left to right, before a condition is tested; an item is
augmented and then the ones after it are set again, from what their FROMs
hold by then.  (The numbered steps of 2002 to 2023, 14.9.28.4 rule 13 e, have
those two the other way about, against their own figure; docs/oracles.md.)
"""
import random
import sys

seed, count = int(sys.argv[1]), int(sys.argv[2]) if len(sys.argv) > 2 else 20
r = random.Random(seed * 7919 + 5)
PICS = ["pic s9(4)", "pic s9(4) comp", "pic s9(5) comp-3", "pic s9(9) comp-5", "pic s9(4) sign leading separate"]
NAMES = ["a", "b", "c", "d"]
LIMIT = 40                                         # a body's passes, then every condition holds
val = {n: 0 for n in NAMES + ["f1", "f2", "n"]}
text, paras, ref = [], [], []


def show(tag): ref.append(tag + "".join(" %s%04d" % ("-" if val[n] < 0 else "+", abs(val[n])) for n in NAMES))


def cond(names, i, step):
    """(text, test): items[i]'s condition, true sooner or later and always once n reaches the limit"""
    x = names[i]
    lim = r.randint(-3, 5)
    op = ">" if step > 0 else "<"
    k = r.random()
    ops = {">": lambda a, b: a > b, "<": lambda a, b: a < b, "=": lambda a, b: a == b, ">=": lambda a, b: a >= b}
    t, f = "%s %s %d" % (x, op, lim), lambda: ops[op](val[x], lim)
    if k < .3:
        y, w, o2 = r.choice(names), r.randint(-2, 5), r.choice(["=", ">", "<"])
        g = f
        t, f = "%s or %s %s %d" % (t, y, o2, w), lambda: g() or ops[o2](val[y], w)
    elif k < .45 and len(names) > 1:
        y = r.choice([z for z in names if z != x])
        t, f = "%s %s %s" % (x, op, y), lambda: ops[op](val[x], val[y])
    h = f
    return "(%s) or n >= %d" % (t, LIMIT), lambda: h() or val["n"] >= LIMIT


class Leave(Exception): pass
class Again(Exception): pass


def statement(i):
    nv = r.choice([1, 2, 2, 2, 3, 3, 4])
    names = r.sample(NAMES, nv)
    after, inline = r.random() < .35, r.random() < .6
    levels = []
    for k, x in enumerate(names):
        fr = r.choice([str(r.randint(-2, 4))] * 2 + ["f1", "f2"] + names[:k] * 3 + [z for z in names if z != x])
        step = r.choice([1, 1, 1, 2, -1, -2])
        by = str(step)
        if r.random() < .15: by, step = "f3", 1
        t, f = cond(names, k, step)
        levels.append((x, fr, step, f, "%s from %s by %s until %s" % (x, fr, by, t)))
    change = (r.choice(names), r.choice([1, -1, 2])) if r.random() < .2 else None
    leave = r.randint(2, 12) if inline and r.random() < .2 else 0
    body = ["add 1 to n", "display \"p%d\" with no advancing" % i, "perform show"]
    if change: body.append("add %d to %s" % (change[1], change[0]))
    if leave: body.append("if n = %d exit perform end-if" % leave)
    head = "perform %swith test %s varying %s" % ("" if inline else "p%d " % i, "after" if after else "before", "\n        after ".join(l[4] for l in levels))
    text.append("    move 0 to n")
    if inline: text.extend(["    " + head] + ["        " + b for b in body] + ["    end-perform"])
    else:
        text.append("    " + head + ".")
        paras.extend(["p%d." % i] + ["    " + b for b in body] + ["    ."])
    text.append("    display \"e%d\" with no advancing perform show." % i)

    def get(s): return val[s] if s in val else int(s)
    def begin(k): val[levels[k][0]] = get(levels[k][1])
    steps = [0]
    def step(k):
        steps[0] += 1
        val[levels[k][0]] += levels[k][2]
        if steps[0] > 400 or any(abs(v) > 999 for v in val.values()): raise Again
        for j in range(k + 1, nv): begin(j)
    def run_body():
        val["n"] += 1
        show("p%d" % i)
        if change: val[change[0]] += change[1]
        if leave and val["n"] == leave: raise Leave
    val["n"] = 0
    for k in range(nv): begin(k)
    try:
        if after:
            while True:
                run_body()
                k = nv - 1
                while k >= 0 and levels[k][3](): k -= 1
                if k < 0: break
                step(k)
        else:
            k = 0                                  # the condition to be tested
            while True:
                if levels[k][3]():
                    if k == 0: break
                    k -= 1; step(k)
                elif k + 1 < nv: k += 1
                else: run_body(); step(k)
    except Leave: pass
    show("e%d" % i)


val["f1"], val["f2"] = r.randint(-2, 3), r.randint(0, 4)
decl = ["01 f1 pic s9(3) value %d." % val["f1"], "01 f2 pic s9(3) comp value %d." % val["f2"], "01 f3 pic 9 value 1.", "01 n pic 9(4) comp."]
decl += ["01 %s %s value 0." % (n, r.choice(PICS)) for n in NAMES] + ["01 e pic +9(4)."]
for i in range(count):
    while True:
        keep = dict(val), len(text), len(paras), len(ref)
        try: statement(i); break
        except Again: val = keep[0]; del text[keep[1]:]; del paras[keep[2]:]; del ref[keep[3]:]
out = ["identification division.", "program-id. gvary%d." % seed, "data division.", "working-storage section."] + decl
out += ["procedure division.", "main1."] + text + ["    stop run."] + paras
out += ["show."] + ["    move %s to e display \" \" e with no advancing." % n for n in NAMES] + ["    display \" \"."]
print("\n".join(out))
sys.stderr.write("".join(x + " \n" for x in ref))
