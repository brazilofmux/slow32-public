#!/usr/bin/env python3
"""ansiscreen.py -- a program's output played onto an 80 by 25 text screen,
printed as dos-monster's -D prints its screen: 25 lines, blanks trimmed.

For the Turbo Crt tests (tests/run-tests.sh): TP 5.5's Crt writes to video
memory, so its screen is what is compared, and p7's Crt writes ANSI, so
its output is played here.  It knows what p7's Crt sends: printable bytes,
CR, LF (as CR LF), BS, and ESC [ ... H f J K m r L M A B C D, with xterm's
deferred wrap at the last column and scrolling inside the scroll region.
Attributes (m) are not kept: the dump has none."""
import re
import sys

ROWS, COLS = 25, 80


def play(data):
    scr = [[' '] * COLS for _ in range(ROWS)]
    r = c = 0
    top, bot = 0, ROWS - 1
    pending = False

    def scroll_up():
        del scr[top]
        scr.insert(bot, [' '] * COLS)

    def newline():
        nonlocal r
        if r == bot:
            scroll_up()
        elif r < ROWS - 1:
            r += 1

    i = 0
    while i < len(data):
        b = data[i]
        if b == 0x1b and i + 1 < len(data) and data[i + 1] == ord('['):
            m = re.match(rb'\x1b\[([0-9;?]*)([A-Za-z])', data[i:])
            if not m:
                i += 1
                continue
            i += m.end()
            if m.group(1).startswith(b'?'):
                continue                # a private mode: the cursor shown or hidden
            ps = [int(x) if x else 0 for x in m.group(1).decode().split(';')] \
                if m.group(1) else []
            f = m.group(2).decode()
            pending = False
            if f in 'Hf':
                r = min(max((ps[0] if ps and ps[0] else 1) - 1, 0), ROWS - 1)
                c = min(max((ps[1] if len(ps) > 1 and ps[1] else 1) - 1, 0),
                        COLS - 1)
            elif f == 'J':
                n = ps[0] if ps else 0
                if n == 2:
                    scr = [[' '] * COLS for _ in range(ROWS)]
                elif n == 0:
                    scr[r][c:] = [' '] * (COLS - c)
                    for k in range(r + 1, ROWS):
                        scr[k] = [' '] * COLS
            elif f == 'K':
                scr[r][c:] = [' '] * (COLS - c)
            elif f == 'r':
                top = (ps[0] - 1) if ps and ps[0] else 0
                bot = (ps[1] - 1) if len(ps) > 1 and ps[1] else ROWS - 1
                r, c = 0, 0
            elif f == 'L':
                for _ in range(ps[0] if ps and ps[0] else 1):
                    del scr[bot]
                    scr.insert(r, [' '] * COLS)
            elif f == 'M':
                for _ in range(ps[0] if ps and ps[0] else 1):
                    del scr[r]
                    scr.insert(bot, [' '] * COLS)
            elif f == 'A':
                r = max(r - (ps[0] if ps and ps[0] else 1), 0)
            elif f == 'B':
                r = min(r + (ps[0] if ps and ps[0] else 1), ROWS - 1)
            elif f == 'C':
                c = min(c + (ps[0] if ps and ps[0] else 1), COLS - 1)
            elif f == 'D':
                c = max(c - (ps[0] if ps and ps[0] else 1), 0)
            continue
        i += 1
        if b == 0x0d:
            c = 0
            pending = False
        elif b == 0x0a:
            c = 0
            pending = False
            newline()
        elif b == 0x08:
            if c > 0:
                c -= 1
            pending = False
        elif b >= 0x20:
            if pending:
                c = 0
                newline()
                pending = False
            scr[r][c] = chr(b)
            if c == COLS - 1:
                pending = True
            else:
                c += 1
    return '\n'.join(''.join(row).rstrip() for row in scr) + '\n'


if __name__ == '__main__':
    sys.stdout.write(play(sys.stdin.buffer.read()))
