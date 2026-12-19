#!/usr/bin/env python3
"""Random DO / ?DO ... +LOOP loops for the kernel, held to the standard.

Each loop's indices (the first 12) are compared with Python's reading
of 6.1.0140: +LOOP ends when the index crosses the boundary between the
limit minus one and the limit, from either side, and ?DO does nothing
when start and limit are equal.  Starts, limits and steps near 0 and
the ends of a cell.  Exits 1 if any loop differs.

    tests/loop-fuzz.py [seed [loops [engine]]]   engine: slow32-fast
"""
import random, subprocess, sys, os
M=1<<32
def s(x): x%=M; return x-M if x>=1<<31 else x
CAP=12
def model(start, limit, step, qdo):
    out=[]; i=start
    if qdo and start==limit: return out
    while len(out)<CAP:
        out.append(s(i))
        d=s(i-limit); d2=d+step
        if (step>0 and d<0<=d2) or (step<0 and d>=0>d2): break
        i=s(i+step)
    return out
random.seed(int(sys.argv[1]) if len(sys.argv)>1 else 1); cases=[]
special=[0,1,-1,2,-2,5,-5,10,0x7fffffff,-0x80000000,0x7ffffffe]
for _ in range(int(sys.argv[2]) if len(sys.argv)>2 else 2000):
    st=random.choice(special) if random.random()<.5 else random.randrange(-20,20)
    li=random.choice(special) if random.random()<.5 else st+random.randrange(-20,20)
    stp=random.choice([1,-1,2,-2,3,-3,5,-7,0x7fffffff,-0x80000000,10])
    q=random.random()<.5
    cases.append((s(st),s(li),stp,q))
prog=['VARIABLE N']
for st,li,stp,q in cases:
    prog.append(f': T 0 N ! {li} {st} {"?DO" if q else "DO"} I . 1 N +! N @ {CAP} = IF LEAVE THEN {stp} +LOOP ; T CR')
k=os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
eng=os.path.join(k,'..','tools','emulator',sys.argv[3] if len(sys.argv)>3 else 'slow32-fast')
out=subprocess.run([eng,'-q','kernel.s32x'],cwd=k,input=('\n'.join(prog)+'\n').encode(),capture_output=True,env={**os.environ,'S32_STDIN_PREFIX':'prelude.fth'}).stdout.decode().split('\n')
bad=0
for c,got in zip(cases,out):
    want=' '.join(map(str,model(*c)))
    if got.strip()!=want:
        bad+=1
        if bad<15: print('BAD',c,'got',got.strip(),'want',want)
print(len(cases),'loops,',bad,'wrong')
sys.exit(1 if bad or len(out)<len(cases) else 0)
