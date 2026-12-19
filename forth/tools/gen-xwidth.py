#!/usr/bin/env python3
"""Write the display-width table XC-WIDTH uses into forth/prelude.fth.

The widths are libutf's rule (~/utf, gen/buildFiles.cpp SaveWidths):
nonspacing and enclosing marks (Mn, Me) and format characters (Cf) are 0
columns wide, East Asian Wide and Fullwidth characters 2, everything else
1.  Only the ranges that are not 1 go into the table, as start end width
triples, between the BEGIN and END lines of the block in the
prelude; the block is replaced whole.

    python3 forth/tools/gen-xwidth.py [UNICODE-DATA-DIR]

The directory holds UnicodeData.txt and EastAsianWidth.txt; it defaults
to ~/utf/gen/data.
"""
import os, re, sys

here = os.path.dirname(os.path.abspath(__file__))
prelude = os.path.join(here, '..', 'prelude.fth')
data = sys.argv[1] if len(sys.argv) > 1 else os.path.expanduser('~/utf/gen/data')

cat = {}
first = None
for line in open(os.path.join(data, 'UnicodeData.txt'), encoding='utf-8'):
    f = line.split(';')
    cp, name, gc = int(f[0], 16), f[1], f[2]
    if name.endswith(', First>'):
        first = cp
        continue
    if name.endswith(', Last>'):
        for c in range(first, cp + 1):
            cat[c] = gc
        continue
    cat[cp] = gc

eaw = {}
version = None
for line in open(os.path.join(data, 'EastAsianWidth.txt'), encoding='utf-8'):
    if version is None:
        m = re.match(r'# EastAsianWidth-([\d.]+)\.txt', line)
        if m:
            version = m.group(1)
    line = line.split('#')[0].strip()
    if not line:
        continue
    r, w = [x.strip() for x in line.split(';')]
    a, _, b = r.partition('..')
    for c in range(int(a, 16), int(b or a, 16) + 1):
        eaw[c] = w

def width(c):
    if c not in eaw:
        return 1
    if cat.get(c) in ('Mn', 'Me', 'Cf'):
        return 0
    return 2 if eaw[c] in ('W', 'F') else 1

ranges = []
for c in range(0x110000):
    w = width(c)
    if w == 1:
        continue
    if ranges and ranges[-1][1] == c - 1 and ranges[-1][2] == w:
        ranges[-1][1] = c
    else:
        ranges.append([c, c, w])

lines = ['\\ BEGIN xchar widths: forth/tools/gen-xwidth.py wrote this, from Unicode %s' % version,
         '\\ (UnicodeData.txt, EastAsianWidth.txt); start end width',
         'CREATE (XWIDTHS)']
for i in range(0, len(ranges), 6):
    lines.append(' '.join('$%X $%X %d' % tuple(r) for r in ranges[i:i + 6]) + ' (XW,)')
lines.append('HERE (XWIDTHS) - 3 CELLS / CONSTANT #XWIDTHS')
lines.append('\\ END xchar widths')

text = open(prelude, encoding='utf-8').read()
m = re.search(r'\\ BEGIN xchar widths.*?\\ END xchar widths\n', text, re.S)
assert m, 'no xchar widths block in the prelude'
text = text[:m.start()] + '\n'.join(lines) + '\n' + text[m.end():]
open(prelude, 'w', encoding='utf-8', newline='\n').write(text)
print('%d ranges, Unicode %s' % (len(ranges), version))
