#!/usr/bin/env python3
# screen.py [--in] FILE [ROWS COLS]: the screen a program's terminal output
# leaves (the term service's ANSI, UTF-8), as its rows with text, numbered
# from 0, after the cursor's place (row and column from 1).  The screen
# tests (run-tests.sh's run_screen, xbc's run_screen) hold a program's
# last screen to one recorded from it and checked against dBASE III
# PLUS's.  --in: the output up to its last clear of the screen -- a
# full-screen command's (BROWSE's) as the last key left it, before the
# clear it ends with.
import re
import sys

args = sys.argv[1:]
cut = args[:1] == ['--in']
if cut:
    args = args[1:]
sys.argv[1:] = args
raw = open(sys.argv[1], 'rb').read()
if cut and b'\x1b[2J' in raw:
    raw = raw[:raw.rfind(b'\x1b[2J')]
data = raw.decode('utf-8', 'replace')
R = int(sys.argv[2]) if len(sys.argv) > 2 else 25
C = int(sys.argv[3]) if len(sys.argv) > 3 else 80
scr = [[' '] * C for _ in range(R)]
r = c = 0
saved = (0, 0)
i = 0
csi = re.compile(r'\x1b\[([?]?)([0-9;]*)([A-Za-z@])')


def scroll():
    scr.pop(0)
    scr.append([' '] * C)


while i < len(data):
    ch = data[i]
    if ch == '\x1b' and data[i + 1:i + 2] == '[':
        m = csi.match(data, i)
        if not m:
            i += 1
            continue
        i = m.end()
        priv, args, f = m.group(1), m.group(2), m.group(3)
        n = [int(x) if x else 0 for x in args.split(';')] if args else []
        a0 = n[0] if n else 0
        if priv:
            continue
        if f in 'Hf':
            r = min(R - 1, (n[0] if len(n) > 0 and n[0] else 1) - 1)
            c = min(C - 1, (n[1] if len(n) > 1 and n[1] else 1) - 1)
        elif f == 'J':
            if a0 == 2:
                scr = [[' '] * C for _ in range(R)]
            elif a0 == 0:
                for cc in range(c, C):
                    scr[r][cc] = ' '
                for rr in range(r + 1, R):
                    scr[rr] = [' '] * C
        elif f == 'K':
            rng = range(c, C) if a0 == 0 else range(0, c + 1) if a0 == 1 else range(C)
            for cc in rng:
                scr[r][cc] = ' '
        elif f == 'A':
            r = max(0, r - (a0 or 1))
        elif f == 'B':
            r = min(R - 1, r + (a0 or 1))
        elif f == 'C':
            c = min(C - 1, c + (a0 or 1))
        elif f == 'D':
            c = max(0, c - (a0 or 1))
        elif f == 's':
            saved = (r, c)
        elif f == 'u':
            r, c = saved
        continue                      # SGR and the rest: no characters
    if ch == '\x1b' and data[i + 1:i + 2] == ']':   # OSC, to its BEL
        end = data.find('\x07', i)
        i = len(data) if end < 0 else end + 1
        continue
    if ch == '\x1b':
        i += 2
        continue
    i += 1
    if ch == '\n':                    # out of raw mode the terminal adds the CR (ONLCR)
        r += 1
        c = 0
        if r >= R:
            scroll()
            r = R - 1
    elif ch == '\r':
        c = 0
    elif ch == '\b':
        c = max(0, c - 1)
    elif ch < ' ':
        pass
    else:
        if c >= C:
            c = 0
            r += 1
            if r >= R:
                scroll()
                r = R - 1
        scr[r][c] = ch
        c += 1
print('cursor', r + 1, c + 1)
for k, row in enumerate(scr):
    t = ''.join(row).rstrip()
    if t:
        print('%2d|%s' % (k, t))
