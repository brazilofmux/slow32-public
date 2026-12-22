#!/usr/bin/env python3
"""shape.py PROG.s32x|PROG.dis [PROFILE]: which functions of a SLOW-32
program keep the calling convention, statically, weighted by a profile.

The gate a function tier would need (docs/plans/dbt-function-tier.md):
a function passes when, on every path,
  - sp moves only by constants: addi or add-zero from sp, or from any
    register known to hold sp + C (fp, or r1 = sp + 2047 for a frame
    past an immediate's reach; a call ends what a caller-saved one knows);
  - at each return and each tail call, sp is back at entry and every
    callee-saved register (r11-r28, fp, lr) holds its entry value --
    never written, or reloaded from the slot its entry value was saved to;
  - control leaves only by return, tail call or call; indirect jumps are
    table jumps (their targets: instructions nothing else reaches).
A return is `jalr r0, lr, 0` with lr holding its entry value: clang
also jumps through a table with that instruction, lr loaded from it.

PROFILE is what `tools/emulator/slow32 -p FILE prog.s32x` writes, the
instructions executed at each code address.  With it the report gives
each function's share of the run and the dynamic count of calls,
returns, tail calls, saves and restores of callee-saved registers, and
other frame loads and stores.  Without it, the static verdicts.

  python3 tools/lifter/shape.py lua.s32x prof.txt
"""
import re, sys, collections

CS = set(range(11, 29)) | {30, 31}
BR = {'beq', 'bne', 'blt', 'bge', 'bltu', 'bgeu'}
LOADS = {'ldw', 'ldh', 'ldhu', 'ldb', 'ldbu'}
STORES = {'stw', 'sth', 'stb'}
NOWRITE = BR | STORES | {'debug', 'halt', 'yield', 'nop', 'assert_eq'}
PAIRW = {'fadd.d', 'fsub.d', 'fmul.d', 'fdiv.d', 'fsqrt.d', 'fneg.d', 'fabs.d', 'fcvt.d.s',
         'fcvt.d.w', 'fcvt.d.wu', 'fcvt.d.l', 'fcvt.d.lu', 'fcvt.l.s', 'fcvt.lu.s', 'fcvt.l.d',
         'fcvt.lu.d', 'fmin.d', 'fmax.d'}


def parse(path):
    insns, labels, order = [], {}, []
    for line in open(path, errors='replace'):
        m = re.match(r'\s+0x([0-9a-f]+): ([0-9a-f]{8})\s+(\S+)\s*(.*)', line)
        if m:
            insns.append((int(m.group(1), 16), int(m.group(2), 16), m.group(3), m.group(4).strip()))
            continue
        m = re.match(r'^([A-Za-z_.$][\w.$]*):\s*$', line)
        if m and insns is not None:
            order.append((m.group(1), len(insns)))
    for name, idx in order:
        if idx < len(insns):
            labels.setdefault(name, insns[idx][0])
    return insns, labels, order


def target(ops, labels):
    t = ops.split(',')[-1].strip()
    if t.startswith('0x'):
        return int(t, 16)
    return labels.get(t)


def memop(ops):
    # "r5, sp+12" (load) or "sp+12, r5" (store): base register and offset
    m = re.search(r'(\w+)([+-]-?\d+)', ops)
    if not m:
        return None, 0
    base = {'sp': 29, 'fp': 30, 'lr': 31, 'zero': 0}.get(m.group(1))
    if base is None:
        base = int(m.group(1)[1:])
    return base, int(m.group(2).replace('+', ''))


REGNO = {'zero': 0, 'sp': 29, 'fp': 30, 'lr': 31}
REGNO.update(('r%d' % r, r) for r in range(32))


def reads(op, ops):
    """The registers an instruction reads, from its text."""
    regs = [REGNO[t] for t in re.findall(r'\b(?:r\d+|zero|sp|fp|lr)\b', ops)]
    if op[0] == 'f' and op.split('.')[-1] in ('d', 'l', 'lu'):     # pairs, by what it converts from
        regs += [r + 1 for r in regs[1:] if 0 < r < 31]
    if op in NOWRITE:
        return set(regs)
    return set(regs[1:])


def analyse(fn_insns, start, end, labels):
    byaddr = {pc: i for i, (pc, *_r) in enumerate(fn_insns)}
    n = len(fn_insns)
    reasons = set()
    # successors, and which instructions something reaches
    succ = [[] for _ in range(n)]
    reached = set([0])
    ijumps = []
    for i, (pc, raw, op, ops) in enumerate(fn_insns):
        rd, rs1 = (raw >> 7) & 31, (raw >> 15) & 31
        nxt = [i + 1] if i + 1 < n else []
        if op in BR:
            t = target(ops, labels)
            if t in byaddr:
                succ[i] = nxt + [byaddr[t]]
            else:
                reasons.add('branch leaves')
                succ[i] = nxt
        elif op == 'jal':
            t = target(ops, labels)
            if rd == 0:
                succ[i] = [byaddr[t]] if t in byaddr else []      # else a tail call
            else:
                succ[i] = nxt
        elif op == 'jalr':
            if rd == 0:
                succ[i] = []
                if not (rs1 == 31 and (raw >> 20) == 0):
                    ijumps.append(i)
            else:
                succ[i] = nxt
        elif op == 'halt':
            succ[i] = []
        else:
            succ[i] = nxt
        reached.update(succ[i])
    orphans = [i for i in range(n) if i not in reached]
    for i in ijumps:
        succ[i] = list(orphans)
    if ijumps and orphans:
        reasons.add('table jump')
    # dataflow: state = (sp, {reg: sp-relative value}, registers holding
    # their entry values, {callee-saved reg: slot holding its entry value})
    init = (0, frozenset(), frozenset(CS), frozenset())
    state = {0: init}
    work = [0]

    def merge(a, b):
        sp = a[0] if a[0] == b[0] else 'X'
        return (sp, a[1] & b[1], a[2] & b[2], a[3] & b[3])

    kinds = {}
    while work:
        i = work.pop()
        sp, bases, O, saved = state[i]
        bases = dict(bases)
        pc, raw, op, ops = fn_insns[i]
        rd, rs1, rs2 = (raw >> 7) & 31, (raw >> 15) & 31, (raw >> 20) & 31
        O = set(O); saved = dict(saved)
        kind = None
        def eoff(base, off):
            if base == 29 and isinstance(sp, int): return sp + off
            if base in bases: return bases[base] + off
            return None
        if op in STORES:
            base, off = memop(ops)
            e = eoff(base, off)
            if e is not None:
                kind = 'frame'
                for r in [r for r, s in saved.items() if s == e]:
                    del saved[r]
                if op == 'stw' and rs2 in CS and rs2 in O:
                    saved[rs2] = e
                    kind = 'save'
        newsp, newbases = sp, dict(bases)
        if op not in NOWRITE and rd != 0 and not (op == 'jalr' and rd == 0):
            writes = [rd] + ([rd + 1] if op in PAIRW and rd < 31 else [])
            restored = False
            if op in LOADS:
                base, off = memop(ops)
                e = eoff(base, off)
                if e is not None:
                    kind = 'frame'
                    if op == 'ldw' and saved.get(rd) == e:
                        restored = True
                        kind = 'restore'
            for w in writes:
                mv = op == 'add' and rs2 == 0          # add rd, rs, zero
                imm = int(ops.split(',')[-1]) if op == 'addi' else (0 if mv else None)
                src = eoff(rs1, imm) if imm is not None else None
                newbases.pop(w, None)
                if w == 29:
                    if src is not None:
                        newsp = src
                    else:
                        newsp = 'X'
                        reasons.add('sp not constant')
                else:
                    if src is not None:
                        newbases[w] = src
                    if w in CS:
                        if restored:
                            O.add(w)
                        else:
                            O.discard(w)
        if op in ('jal', 'jalr') and rd != 0:
            kind = 'call'
            O.add(0)                    # a call has been made on every way here
            for r in [r for r in newbases if r not in CS]:
                del newbases[r]
        exits = False
        if op == 'jalr' and rd == 0 and rs1 == 31 and (raw >> 20) == 0:
            if 31 in O:
                exits, kind = True, 'return'
            else:
                reasons.add('jump through lr')
        if op == 'jal' and rd == 0 and target(ops, labels) not in byaddr:
            exits, kind = True, 'tail'
        if op == 'jalr' and rd == 0 and i in ijumps and not orphans:
            exits, kind = True, 'tail'
        if exits:
            if newsp != 0:
                reasons.add('sp unbalanced at exit')
            missing = CS - O
            if missing:
                reasons.add('callee-saved not restored: ' + ','.join('r%d' % r for r in sorted(missing)))
        kinds[i] = kind
        out = (newsp, frozenset(newbases.items()), frozenset(O), frozenset(saved.items()))
        for s in succ[i]:
            if s not in state:
                state[s] = out
                work.append(s)
            else:
                m = merge(state[s], out)
                if m != state[s]:
                    state[s] = m
                    work.append(s)
    # its caller's registers, read before any way here has written them:
    # passed by a convention of its own (a save is no read; and what it has
    # saved and reads after a call is that call's answer)
    for i, (_sp, bases, O, saved) in state.items():
        _pc, raw, op, ops = fn_insns[i]
        rs1, rs2 = (raw >> 15) & 31, (raw >> 20) & 31
        own = reads(op, ops) & (O - {0, 31} - (set(dict(saved)) if 0 in O else set()))
        if op == 'stw' and (rs1 == 29 or rs1 in dict(bases)):
            own.discard(rs2)
        for r in sorted(own):
            reasons.add('reads a callee-saved register: r%d' % r)
    if any(s[0] == 'X' for s in state.values()):
        reasons.add('sp not constant')
    return reasons, kinds


def main():
    if len(sys.argv) < 2:
        sys.exit(__doc__)
    src = sys.argv[1]
    if src.endswith('.s32x'):
        import os, subprocess, tempfile
        dis = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'utilities', 'slow32dis')
        out = subprocess.run([dis, src], capture_output=True, text=True, errors='replace')
        if out.returncode != 0:
            sys.exit('slow32dis failed: ' + out.stderr[-400:])
        f = tempfile.NamedTemporaryFile('w', suffix='.dis', delete=False)
        f.write(out.stdout); f.close()
        src = f.name
    insns, labels, order = parse(src)
    prof = collections.Counter()
    if len(sys.argv) > 2:
        for line in open(sys.argv[2]):
            p = line.split()
            if len(p) >= 2:
                try:
                    prof[int(p[0], 16)] += int(p[1])
                except ValueError:
                    pass
    starts = sorted(set(idx for _, idx in order))
    names = {}
    for name, idx in order:
        names.setdefault(idx, name)
    total = sum(prof.values())
    rows = []
    agg = collections.Counter()
    for k, s in enumerate(starts):
        e = starts[k + 1] if k + 1 < len(starts) else len(insns)
        fi = insns[s:e]
        if not fi:
            continue
        reasons, kinds = analyse(fi, fi[0][0], fi[-1][0] + 4, labels)
        dyn = sum(prof[pc] for pc, *_ in fi)
        ok = not (reasons - {'table jump'})
        for i, kd in kinds.items():
            c = prof[fi[i][0]]
            agg[(kd, ok)] += c
        agg[('all', ok)] += dyn
        rows.append((dyn, names[s], ok, sorted(reasons)))
    rows.sort(reverse=True)
    print('dynamic instructions: %d' % total)
    for ok in (True, False):
        print('%s functions: %5.1f%% of instructions' % ('passing' if ok else 'failing', 100.0 * agg[('all', ok)] / max(total, 1)))
    for kd in ('call', 'return', 'tail', 'save', 'restore', 'frame'):
        a, b = agg[(kd, True)], agg[(kd, False)]
        print('  %-8s %12d  (%4.1f%% of instructions)' % (kd, a + b, 100.0 * (a + b) / max(total, 1)))
    print('\nhottest functions:')
    for dyn, name, ok, reasons in rows[:30]:
        print('  %5.1f%%  %-28s %s  %s' % (100.0 * dyn / max(total, 1), name, 'pass' if ok else 'FAIL', '; '.join(reasons)))
    nf = sum(1 for r in rows if not r[2])
    print('\nfunctions: %d, failing %d' % (len(rows), nf))
    why = collections.Counter()
    for dyn, name, ok, reasons in rows:
        for r in reasons:
            why[r.split(':')[0]] += 1
    for r, c in why.most_common():
        print('  %4d  %s' % (c, r))


if __name__ == '__main__':
    main()
