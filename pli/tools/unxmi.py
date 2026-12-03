#!/usr/bin/env python3
"""unxmi.py XMI OUTDIR: a TSO TRANSMIT file's members as text files.

For the CBT tape (tests/cbt.py), whose files are TRANSMIT (XMIT) data
sets in zips.  NETDATA segments -> records; an IEBCOPY unload (a PDS)
is split into members by its directory's TTR order; a sequential data
set is one file, SEQ.  A member that is itself a TRANSMIT file is
unpacked beside it (NAME.x/), and an IEBUPDTE deck (./ ADD NAME=) is
split into its members (NAME.d/).  Records that look like text are
decoded as code page 037 and written as UTF-8 lines, trailing blanks
off -- fixed-length records as they are, variable-length ones with
their sequence numbers first, as on the tape; anything else is kept
as NAME.bin."""
import os, sys

INMR01 = 'INMR01'.encode('cp037')


def segments(data):
    recs, cur, ctl, i = [], b'', False, 0
    while i + 2 <= len(data):
        ln, fl = data[i], data[i + 1]
        if ln < 2:
            break
        if fl & 0x80:
            cur, ctl = b'', bool(fl & 0x20)
        cur += data[i + 2:i + ln]
        if fl & 0x40:
            recs.append((ctl, cur))
        i += ln
    return recs


def textunits(rec):
    """INMRxx control record -> {key: [values]}"""
    out, p = {}, 6
    while p + 4 <= len(rec):
        key = int.from_bytes(rec[p:p + 2], 'big'); n = int.from_bytes(rec[p + 2:p + 4], 'big'); p += 4
        vals = []
        for _ in range(n):
            if p + 2 > len(rec):
                break
            l = int.from_bytes(rec[p:p + 2], 'big'); vals.append(rec[p + 2:p + 2 + l]); p += 2 + l
        out.setdefault(key, []).extend(vals)
    return out


def inmr02_info(recs):
    info = []
    for c, r in recs:
        if c and r[:6] == 'INMR02'.encode('cp037'):
            # INMR02 nnnn then text units
            p, tu = 10, {}
            while p + 4 <= len(r):
                key = int.from_bytes(r[p:p + 2], 'big'); n = int.from_bytes(r[p + 2:p + 4], 'big'); p += 4
                vals = []
                for _ in range(n):
                    l = int.from_bytes(r[p:p + 2], 'big'); vals.append(r[p + 2:p + 2 + l]); p += 2 + l
                tu[key] = vals
            info.append(tu)
    return info


def num(b):
    return int.from_bytes(b, 'big') if b else 0


def is_text(b):
    if not b:
        return False
    good = sum(1 for x in b[:4000] if x == 0x40 or 0x4a <= x <= 0xf9)
    return good / min(len(b), 4000) > 0.95


def split_pds(body):
    # body: data records after COPYR1/COPYR2, concatenated
    ents, p = [], 0
    while p + 276 <= len(body) and body[p + 9] == 8 and int.from_bytes(body[p + 10:p + 12], 'big') == 256:
        blk = body[p + 20:p + 276]
        used = int.from_bytes(blk[:2], 'big'); q = 2
        while q < used and q + 12 <= len(blk):
            nm = blk[q:q + 8]
            ttr = (int.from_bytes(blk[q + 8:q + 10], 'big'), blk[q + 10]); c = blk[q + 11]
            if nm == b'\xff' * 8:
                break
            ents.append((nm.decode('cp037').rstrip(), ttr, c))
            q += 12 + 2 * (c & 0x1f)
        p += 276
    # skip to member data: the first count with dl != 256 or kl == 0
    while p + 12 <= len(body) and not (body[p + 9] == 0 and int.from_bytes(body[p + 10:p + 12], 'big') > 0):
        p += 12 if body[p + 9] == 0 and int.from_bytes(body[p + 10:p + 12], 'big') == 0 else 1
    members, cur = [], b''
    while p + 12 <= len(body):
        kl = body[p + 9]; dl = int.from_bytes(body[p + 10:p + 12], 'big')
        if dl == 0:
            members.append(cur); cur = b''
            p += 12 + kl
            continue
        cur += body[p + 12 + kl:p + 12 + kl + dl]
        p += 12 + kl + dl
    if cur:
        members.append(cur)
    real = sorted({t: n for n, t, c in ents if not c & 0x80}.items())
    names = [n for t, n in real]
    out = []
    for i, m in enumerate(members):
        out.append((names[i] if i < len(names) else 'MEMBER%03d' % i, m))
    return out


def write_text(path, data, lrecl):
    lines = [data[i:i + lrecl].decode('cp037').rstrip() for i in range(0, len(data), lrecl)]
    # IEBUPDTE deck?
    if any(l.startswith('./ ') and 'ADD' in l and 'NAME=' in l for l in lines[:3]):
        d = path + '.d'; os.makedirs(d, exist_ok=True); f = None
        for l in lines:
            if l.startswith('./ ') and ' ADD ' in ' ' + l[3:] + ' ':
                nm = l.split('NAME=')[1].split(',')[0].split()[0] if 'NAME=' in l else 'X'
                if f: f.close()
                f = open(os.path.join(d, nm), 'w', encoding='utf-8')
                continue
            if l.startswith('./ ') and ('ENDUP' in l):
                continue
            if f: f.write(l + '\n')
        if f: f.close()
        return
    with open(path, 'w', encoding='utf-8') as f:
        f.write('\n'.join(lines) + '\n')


def unpack(data, out, depth=0):
    os.makedirs(out, exist_ok=True)
    recs = segments(data)
    info = inmr02_info(recs)
    lrecl = 80; util = []
    for tu in info:
        u = tu.get(0x1028)
        if u: util.append(u[0].decode('cp037'))
        if 0x0042 in tu: lrecl = num(tu[0x0042][0]) or lrecl
    datarecs = [r for c, r in recs if not c]
    if 'IEBCOPY' in util and len(datarecs) > 2:
        # COPYR1: X'00CA6D0F', DSORG, BLKSIZE, LRECL, RECFM
        lrecl = num(datarecs[0][8:10]) or 80
        if datarecs[0][10] & 0xc0 == 0x40:      # V: blocks of records
            lrecl = -1
        elif datarecs[0][10] & 0xc0 != 0x80:    # U
            lrecl = 0
        body = b''.join(datarecs[2:])
        for name, m in split_pds(body):
            emit(os.path.join(out, name), m, lrecl, depth)
    else:
        emit(os.path.join(out, 'SEQ'), b''.join(datarecs), lrecl, depth)


def unblock_v(m):
    out, p = [], 0
    while p + 4 <= len(m):
        bl = int.from_bytes(m[p:p + 2], 'big')
        if bl < 4: break
        q, end = p + 4, p + bl
        while q + 4 <= end:
            rl = int.from_bytes(m[q:q + 2], 'big')
            if rl < 4: break
            out.append(m[q + 4:q + rl]); q += rl
        p = end
    return out


def emit(path, m, lrecl, depth):
    if lrecl == -1:
        recs = unblock_v(m)
        b = b''.join(recs)
        if recs and is_text(b[:4000]):
            with open(path, 'w', encoding='utf-8') as f:
                f.write('\n'.join(r.decode('cp037').rstrip() for r in recs) + '\n')
        else:
            open(path + '.bin', 'wb').write(m)
        return
    if INMR01 in m[:16] and depth < 4:
        # a TRANSMIT file stored in 80-byte records
        unpack(m, path + '.x', depth + 1)
    elif lrecl and is_text(m[:lrecl * 50]):
        write_text(path, m, lrecl)
    else:
        open(path + '.bin', 'wb').write(m)


if __name__ == '__main__':
    unpack(open(sys.argv[1], 'rb').read(), sys.argv[2])
