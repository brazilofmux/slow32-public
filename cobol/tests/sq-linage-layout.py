#!/usr/bin/env python3
# tests/sq-linage-layout.py SQDIR: check the page layout CCVS-85's LINAGE
# programs claim for their own print files (cobol ISSUES-146).  SQ201M and
# SQ208M-SQ210M print what each logical page should hold -- "THE FIRST
# LOGICAL PAGE SHOULD CONTAIN 19 DETAIL LINES, 1 FOOTING LINE, BE PRECEDED
# BY 2 BLANK LINES" -- and the suite's tallies look only at LINAGE-COUNTER,
# so a layout a line off passes them.  Each claim below is the program's
# sentence turned into the runs of lines it describes: D a detail line, F a
# footing line, E the line an END-OF-PAGE phrase printed, B a blank line.
# Harness gate 5 runs it on the CCVS run's SQ directory; exit 0 when every
# claim holds.
import os, sys


def lines(path):
    data = open(path, encoding='latin-1').read()
    if '\f' in data:
        raise SystemExit(f'{os.path.basename(path)}: a form feed in a LINAGE file')
    return data.split('\n')


def kind(text):
    t = text.rstrip()
    if not t.strip():
        return 'B'
    if 'THIS IS LINE' in t and 'FOOTING LINE' in t:
        return 'F'
    if 'THIS IS LINE' in t and 'DETAIL LINE' in t:
        return 'D'
    if 'PRINTED FROM AN EOP' in t:
        return 'E'
    return 'O'


def runs(ls):
    out = []
    for l in ls:
        k = kind(l)
        if out and out[-1][0] == k:
            out[-1][1] += 1
        else:
            out.append([k, 1])
    return ' ' + ' '.join(f'{k}{n}' for k, n in out) + ' '


def index_of(ls, words):
    for i, l in enumerate(ls):
        if words in l:
            return i
    return None


# (program, claim as the program words it, the runs it means, how many times)
CLAIMS = [
    ('SQ201M', '50 lines in the page body: 44 detail lines and 6 footing lines, '
               'consecutive, followed by 16 top and bottom blank lines (four EOP tests, '
               '132 detail lines each)',
     'D44 F6 B16 D44 F6 B16 D44 F6', 4),
    ('SQ208M', 'first page 65 detail lines, 1 footing line, followed by 1 blank line; '
               'succeeding pages 29 detail lines, 1 footing line, separated by 3 blank lines',
     'D65 F1 B1 D29 F1 B3 D29 F1', 1),
    ('SQ208M', 'first page 19 detail lines, 1 footing line, preceded by 2 blank lines, '
               'followed by 4; succeeding pages 39 and 1, separated by 3',
     'B2 D19 F1 B4 D39 F1 B3 D39 F1', 1),
    ('SQ208M', 'first page 15 detail lines, preceded by 2 blank lines, followed by 9; '
               'succeeding pages 40, separated by 3',
     'B2 D15 B9 D40 B3 D40 B3 D40', 1),
    ('SQ208M', 'LINAGE 1, TOP 0: each page 1 detail line, separated by 2 blank lines, '
               'the first not preceded by any',
     'O1 D1 B2 D1 B2 D1 B2', 1),
    ('SQ208M', 'FOOTING 1, BOTTOM 0: each page 1 detail line, 1 footing line, '
               'separated by 1 blank line',
     'D1 F1 B1 D1 F1 B1 D1 F1 B1', 1),
    ('SQ208M', 'BEFORE: 39 detail lines on the 1st page, the EOP line the last line on it, '
               'the remaining 21 on the 2nd',
     'D39 E1 B2 D21', 1),
    ('SQ208M', 'AFTER: 39 detail lines on the 1st page, the EOP line the first line on the 2nd, '
               'the remaining 21 there',
     'D39 B2 E1 D21', 1),
    ('SQ209M', 'BEFORE: 40 detail lines on the 1st page, the EOP line the first line on the 2nd, '
               'the remaining 20 there',
     'D40 B2 E1 D20', 1),
    ('SQ209M', 'AFTER: 39 detail lines on the 1st page, the EOP line following detail line 40 '
               'as the 2nd line on the 2nd page, 21 there',
     'D39 B2 D1 E1 D20', 1),
    ('SQ210M', 'the first page 20 detail lines, the succeeding ones 30, separated by 5 blank lines',
     'B5 D20 B5 D30 B5 D30', 1),
]


def main():
    d = sys.argv[1]
    bad = []
    n = 0
    cache = {}
    for prog, says, want, times in CLAIMS:
        path = os.path.join(d, prog + '.report')
        if not os.path.exists(path):
            bad.append(f'{prog} wrote no report')
            continue
        ls = cache.setdefault(prog, lines(path))
        got = runs(ls).count(' ' + want + ' ')
        n += 1
        if got < times:
            bad.append(f'{prog}: {says} -- "{want}" {got} times, not {times}')
    # positions on the page: SQ201M's page is 10 + 50 + 6 lines, SQ209M's 2 + 40
    for prog, page, checks in (
            ('SQ201M', 66, [('THIS LINE WAS WRITTEN BY A WRITE ADVANCING PAGE', 10,
                             'the first line of a new logical page, after its 10 top lines')]),
            ('SQ209M', 42, [('AS THE LAST LINE ON THIS LOGICAL PAGE', 41,
                             'the last line of its logical page'),
                            ('AS THE FIRST LINE ON A NEW LOGICAL PAGE', 2,
                             'the first line of the next page, three lines below')])):
        ls = cache.get(prog)
        if ls is None:
            continue
        for words, line, says in checks:
            i = index_of(ls, words)
            n += 1
            if i is None or i % page != line:
                bad.append(f'{prog}: "{words}" not {says} (line {None if i is None else i % page + 1} of the page)')
    if bad:
        print(bad[0])
        print(f'{len(bad)} of {n} LINAGE layout claims fail')
        return 1
    print(f'{n} LINAGE layout claims of SQ201M, SQ208M-SQ210M hold')
    return 0


if __name__ == '__main__':
    sys.exit(main())
