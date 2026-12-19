#!/usr/bin/env python3
"""Random arithmetic for the kernel, held to Python's exact answers.

Every Core arithmetic, comparison and logic word, the mixed ones, and
the Double-Number word set's arithmetic (M*/ with a three-cell
product), on random cells with the awkward values (0, -1, MIN-N,
MAX-N) mixed in; the expected results computed here with 32-bit cells
and symmetric division, as the kernel divides.  Prints each case that
differs and exits 1 if any did.

    tests/arith-fuzz.py [seed [rounds [engine]]]   engine: slow32-fast
"""
import random, subprocess, sys, os
M=1<<32; D=1<<64
def s(x): x%=M; return x-M if x>=1<<31 else x
def u(x): return x%M
def sd(x): x%=D; return x-D if x>=1<<63 else x
def tdiv(a,b):  # symmetric
    q=abs(a)//abs(b); q=-q if (a<0)!=(b<0) else q; return q, a-q*b
def fdiv(a,b): q=a//b; return q, a-q*b
def dsplit(d): d%=D; return [s(d), s(d>>32)]
interesting=[0,1,-1,2,-2,3,7,-7,0x7fffffff,-0x80000000,0x80000001-M,0xffff,0x10000,12345,-12345,31,32,33]
def r():
    return random.choice(interesting) if random.random()<.4 else s(random.getrandbits(32) >> random.randrange(32))
cases=[]
def add(src, exp): cases.append((src,' '.join(str(e) for e in exp)))
random.seed(int(sys.argv[1]) if len(sys.argv)>1 else 1)
for _ in range(int(sys.argv[2]) if len(sys.argv)>2 else 300):
    a,b,c=r(),r(),r()
    add(f'{a} {b} +',[s(a+b)]); add(f'{a} {b} -',[s(a-b)]); add(f'{a} {b} *',[s(a*b)])
    add(f'{a} NEGATE',[s(-a)]); add(f'{a} ABS',[s(abs(a))])
    add(f'{a} {b} MIN',[min(a,b)]); add(f'{a} {b} MAX',[max(a,b)])
    add(f'{a} 2*',[s(a*2)]); add(f'{a} 2/',[a>>1]); add(f'{a} 1+',[s(a+1)]); add(f'{a} 1-',[s(a-1)])
    n=random.randrange(32)
    add(f'{a} {n} LSHIFT',[s(u(a)<<n)]); add(f'{a} {n} RSHIFT',[s(u(a)>>n)])
    add(f'{a} {b} AND',[s(a&b)]); add(f'{a} {b} OR',[s(a|b)]); add(f'{a} {b} XOR',[s(a^b)]); add(f'{a} INVERT',[s(~a)])
    F=lambda t: -1 if t else 0
    add(f'{a} {b} <',[F(a<b)]); add(f'{a} {b} >',[F(a>b)]); add(f'{a} {b} U<',[F(u(a)<u(b))]); add(f'{a} {b} U>',[F(u(a)>u(b))])
    add(f'{a} {b} =',[F(a==b)]); add(f'{a} {b} <>',[F(a!=b)]); add(f'{a} 0<',[F(a<0)]); add(f'{a} 0>',[F(a>0)]); add(f'{a} 0=',[F(a==0)])
    add(f'{a} {b} {c} WITHIN',[F(u(a-b)<u(c-b))])
    add(f'{a} {b} M*',dsplit(a*b)); add(f'{a} {b} UM*',dsplit(u(a)*u(b)))
    add(f'{a} S>D',dsplit(a))
    if b!=0:
        if not (a==-M//2 and b==-1):
            q,m=tdiv(a,b); add(f'{a} {b} /',[q]); add(f'{a} {b} MOD',[m]); add(f'{a} {b} /MOD',[m,q])
        q,m=tdiv(a*c,b)
        if -M//2<=q<M//2: add(f'{a} {c} {b} */',[q]); add(f'{a} {c} {b} */MOD',[m,q])
        d=a*c
        q,m=tdiv(d,b)
        if -M//2<=q<M//2: add(f'{a} {c} M* {b} SM/REM',[m,q])
        q,m=fdiv(d,b)
        if -M//2<=q<M//2: add(f'{a} {c} M* {b} FM/MOD',[m,q])
        ud=u(a)*u(c); q,m=divmod(ud,u(b))
        if q<M: add(f'{a} {c} UM* {b} UM/MOD',[s(m),s(q)])
    da,db=random.getrandbits(64),random.getrandbits(64)
    add(f'{s(da)} {s(da>>32)} {s(db)} {s(db>>32)} D+',dsplit(da+db))
    add(f'{s(da)} {s(da>>32)} {b} M+',dsplit(sd(da)+b))
    # the Double-Number word set (8.6): d values as their two cells
    if random.random()<.3: da=random.choice([0,1,D-1,1<<63,(1<<63)-1,1<<32,(1<<32)-1,D-(1<<32)])
    if random.random()<.3: db=random.choice([0,1,D-1,1<<63,(1<<63)-1,1<<32,(1<<32)-1])
    A,B=sd(da),sd(db); dA=f'{s(da)} {s(da>>32)}'; dB=f'{s(db)} {s(db>>32)}'
    add(f'{dA} {dB} D-',dsplit(A-B)); add(f'{dA} DNEGATE',dsplit(-A)); add(f'{dA} DABS',dsplit(abs(A)))
    add(f'{dA} D2*',dsplit(A*2)); add(f'{dA} D2/',dsplit(A>>1))
    add(f'{dA} {dB} DMAX',dsplit(max(A,B))); add(f'{dA} {dB} DMIN',dsplit(min(A,B)))
    add(f'{dA} {dB} D<',[F(A<B)]); add(f'{dA} {dB} D=',[F(A==B)]); add(f'{dA} {dB} DU<',[F(da%D<db%D)])
    add(f'{dA} D0<',[F(A<0)]); add(f'{dA} D0=',[F(A==0)])
    if -M//2<=A<M//2: add(f'{dA} D>S',[A])
    add(f'{dA} D.',[A])
    n1,n2=r(),abs(r()) or 1
    if n2>0 and n2<M//2:
        t=A*n1; q=abs(t)//n2*(1 if t>=0 else -1)   # symmetric, as the kernel divides
        if -(1<<63)<=q<(1<<63): add(f'{dA} {n1} {n2} M*/',dsplit(q))
prog=[': T. ( -- ) DEPTH 0 ?DO DEPTH 1- ROLL . LOOP CR ;']
for src,_ in cases: prog.append(src+' T.')
k=os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
eng=os.path.join(k,'..','tools','emulator',sys.argv[3] if len(sys.argv)>3 else 'slow32-fast')
out=subprocess.run([eng,'-q','kernel.s32x'],cwd=k,input=('\n'.join(prog)+'\n').encode(),capture_output=True,env={**os.environ,'S32_STDIN_PREFIX':'prelude.fth'}).stdout.decode().split('\n')
bad=0
for (src,exp),got in zip(cases,out):
    if got.strip()!=exp: bad+=1; print('BAD',src,'got',got.strip(),'want',exp) if bad<20 else None
print(len(cases),'cases,',bad,'wrong')
sys.exit(1 if bad or len(out)<len(cases) else 0)
