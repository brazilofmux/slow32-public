
{ ---------------------------------------------- s32/gen.pas: emitting }

{ SLOW-32 assembly, in the subset slow32asm and the self-hosted s32-as
  both take.  Expressions are evaluated in r11..r28 as a stack (rh slots
  in use); a real takes an even-odd pair, a slot skipped (a pad) when
  needed.  A Pascal call spills the live slots first; a call into the C
  run-time needs no spill, because C preserves r11..r28.

  Arguments are words, evaluated into r11 up exactly as they will be
  laid out: a real's two words start at an odd word number (an even
  register).  The first eight words go in r3..r10, the rest on the
  stack.

  Frames: r30 is the frame pointer (the stack pointer at entry), with
  the return address at -4, the caller's r30 at -8, the static link at
  -12, a function's result at -20 (8 bytes), then the parameter words,
  word k at base + 4k where base is -20 - 4 * (words), copied there by
  the prologue from registers and from above the frame; locals below.
  Program-level variables are static.  Branches reach 4 KB, so a forward
  conditional jump is a short branch around a jal. }

{ the characters of o up to its first blank }
procedure wname(o: opname);
var
   i: integer;
begin
   i := 1;
   while i <= 8 do
      if o[i] = ' ' then
         i := 9
      else begin
         write(obj, o[i]);
         i := i + 1
      end
end;

procedure wop(o: opname);
begin
   write(obj, '        ');
   wname(o)
end;

procedure wlab(n: integer);
begin
   write(obj, '.L', n:1)
end;

procedure emitr(o: opname; d, a, b: integer);
begin
   wop(o);
   writeln(obj, ' r', d:1, ', r', a:1, ', r', b:1);
   pc := pc + 4
end;

procedure emiti(o: opname; d, a, imm: integer);
begin
   wop(o);
   writeln(obj, ' r', d:1, ', r', a:1, ', ', imm:1);
   pc := pc + 4
end;

{ a load: o rd, rbase+off, off in -2048..2047 }
procedure emitld(o: opname; d, base, off: integer);
begin
   wop(o);
   writeln(obj, ' r', d:1, ', r', base:1, '+', off:1);
   pc := pc + 4
end;

{ a store: o rbase+off, rs }
procedure emitst(o: opname; base, off, s: integer);
begin
   wop(o);
   writeln(obj, ' r', base:1, '+', off:1, ', r', s:1);
   pc := pc + 4
end;

procedure emitb(o: opname; a, b, lab: integer);
begin
   wop(o);
   write(obj, ' r', a:1, ', r', b:1, ', ');
   wlab(lab);
   writeln(obj);
   pc := pc + 4
end;

procedure gjump(lab: integer);
begin
   wop('jal     ');
   write(obj, ' r0, ');
   wlab(lab);
   writeln(obj);
   pc := pc + 4
end;

procedure glabel(lab: integer);
begin
   wlab(lab);
   writeln(obj, ':')
end;

function gnewlabel: integer;
begin
   labcnt := labcnt + 1;
   gnewlabel := labcnt
end;

{ the registers in use: a statement must leave them as it found them }
function gregs: integer;
begin
   gregs := rh
end;

function gpc: integer;
begin
   gpc := pc
end;

{ the name of symbol s, as an assembly comment }
procedure gcomment(s: integer);
var
   k: integer;
begin
   write(obj, '# ');
   for k := 0 to syms[s].len - 1 do write(obj, pool[syms[s].name + k]);
   writeln(obj)
end;

{ rd := v }
procedure loadimm(d, v: integer);
var
   hi, lo: integer;
begin
   if (v >= -2048) and (v <= 2047) then
      emiti('addi    ', d, 0, v)
   else begin
      if v >= 0 then begin
         hi := v div 4096;
         lo := v mod 4096;
         if lo >= 2048 then begin
            lo := lo - 4096;
            hi := hi + 1
         end
      end else begin
         hi := v div 4096;           { toward zero }
         lo := v - hi * 4096;        { -4095 .. 0 }
         if lo < -2048 then begin
            lo := lo + 4096;
            hi := hi - 1
         end
      end;
      if hi < 0 then hi := hi + 1048576;
      wop('lui     ');
      writeln(obj, ' r', d:1, ', ', hi:1);
      pc := pc + 4;
      if lo <> 0 then emiti('addi    ', d, d, lo)
   end
end;

function fits12(v: integer): boolean;
begin
   fits12 := (v >= -2048) and (v <= 2047)
end;

{ rd := rs + v; r1 is the scratch when v is large }
procedure addimm(d, s, v: integer);
begin
   if fits12(v) then begin
      if (v <> 0) or (d <> s) then emiti('addi    ', d, s, v)
   end else begin
      loadimm(1, v);
      emitr('add     ', d, s, 1)
   end
end;

{ a load or store at rbase+off for any off; r1 is the scratch }
procedure memop(isload: boolean; o: opname; r, base, off: integer);
begin
   if not fits12(off) then begin
      loadimm(1, off);
      emitr('add     ', 1, 1, base);
      base := 1;
      off := 0
   end;
   if isload then emitld(o, r, base, off) else emitst(o, base, off, r)
end;

{ ---------------------------------------------------------- registers }

function getreg: integer;
begin
   if rh = nregs then error(37);
   ispad[rh] := false;
   rh := rh + 1;
   getreg := rfirst + rh - 1
end;

{ a pair for a double: an even register and the next }
function getpair: integer;
begin
   if odd(rfirst + rh) then begin
      if rh = nregs then error(37);
      ispad[rh] := true;
      rh := rh + 1
   end;
   if rfirst + rh + 1 > rfirst + nregs - 1 then error(37);
   ispad[rh] := false;
   ispad[rh + 1] := false;
   rh := rh + 2;
   getpair := rfirst + rh - 2
end;

{ free the pads left on top.  (The compiler's own source never leans on
  and/or short-circuiting: an ISO compiler may evaluate both
  operands.) }
procedure poppads;
var
   done: boolean;
begin
   done := false;
   while not done do
      if rh = 0 then
         done := true
      else if ispad[rh - 1] then begin
         ispad[rh - 1] := false;
         rh := rh - 1
      end else
         done := true
end;

procedure freereg(r: integer);
begin
   if r >= rfirst then begin
      rh := rh - 1;
      poppads
   end
end;

procedure freepair(r: integer);
begin
   rh := rh - 2;
   poppads
end;

function isreal(var x: item): boolean;
begin
   isreal := typs[x.typ].form = freal
end;

{ free what x holds: an address, a value, or a double's pair }
procedure gfreeval(var x: item);
begin
   if x.mode = mind then freereg(x.r)
   else if x.mode = mreg then
      if isreal(x) then freepair(x.r) else freereg(x.r)
end;

procedure gstatement;     { between statements no register is in use }
begin
   rh := 0
end;

{ a register holding the frame pointer of level l; 30 if it is ours }
function gbase(l: integer): integer;
var
   r, k: integer;
begin
   if l = level then
      gbase := 30
   else begin
      r := getreg;
      emitld('ldw     ', r, 30, offsl);
      for k := 1 to level - l - 1 do emitld('ldw     ', r, r, offsl);
      gbase := r
   end
end;

{ The name a routine or variable is known by outside.  A segment's
  routine: p7e_ and its name, cut to extlen.  A Turbo unit's export:
  p7u_, the unit's name, _, its own; its initialisation p7i_ and the
  unit's name.  (The front end gives a unit's exports their place,
  syms[s].uord, for a target whose names are short to name them by.) }
procedure wextname(s: integer);
var
   k, n, u: integer;
begin
   u := syms[s].unit;
   if u = 0 then begin
      n := syms[s].len;
      if n > extlen then n := extlen;
      write(obj, 'p7e_');
      for k := 0 to n - 1 do write(obj, pool[syms[s].name + k])
   end else begin
      if syms[s].uord = 0 then write(obj, 'p7i_')
      else write(obj, 'p7u_');
      for k := 0 to ulen[u] - 1 do write(obj, parpool[uname[u] + k]);
      if syms[s].uord <> 0 then begin
         write(obj, '_');
         for k := 0 to syms[s].len - 1 do
            write(obj, pool[syms[s].name + k])
      end
   end
end;

{ data label n: input and output are named, a program's own objects
  that its segments share; a negative n is the unit variable -n's }
procedure wglob(n: integer);
begin
   if n < 0 then wextname(-n)
   else if n = stdlab[1] then write(obj, 'p7_input')
   else if n = stdlab[2] then write(obj, 'p7_output')
   else if n = stdlab[3] then write(obj, 'p7_randseed')
   else if n = stdlab[4] then write(obj, 'p7_filemode')
   else if n = stdlab[5] then write(obj, 'p7_exitproc')
   else if n = stdlab[6] then write(obj, 'p7_exitcode')
   else if n = stdlab[7] then write(obj, 'p7_erroraddr')
   else if n = stdlab[8] then write(obj, 'p7_inoutres')
   else if n = stdlab[9] then write(obj, 'p7_heaperror')
   else write(obj, '.Lg', n:1)
end;


{ the load and store for x: a byte for an element of a packed array;
  otherwise as wide as its type (Turbo's are 1, 2 or 4 bytes), signed
  if its values can be negative }
procedure ldst(var x: item; var ld, st: opname);
var
   n: integer;
   neg: boolean;
begin
   n := scalarsize;
   neg := false;
   if x.typ > 0 then begin
      n := typs[x.typ].size;
      neg := typs[x.typ].lo < 0
   end;
   if x.pk then begin
      ld := 'ldbu    ';
      st := 'stb     '
   end else if n = 1 then begin
      if neg then ld := 'ldb     ' else ld := 'ldbu    ';
      st := 'stb     '
   end else if n = 2 then begin
      if neg then ld := 'ldh     ' else ld := 'ldhu    ';
      st := 'sth     '
   end else begin
      ld := 'ldw     ';
      st := 'stw     '
   end
end;

{ a call into the run-time, the source line in p7_line first: an
  error the library finds itself (a digit expected, a field width
  less than 1) is told at the line of the statement that called it }
procedure gcallrt(o: opname);
begin
   if o <> 'p7_err  ' then begin
      loadimm(2, prevline);
      wop('lui     ');
      writeln(obj, ' r1, %hi(p7_line)');
      wop('stw     ');
      writeln(obj, ' r1+%lo(p7_line), r2');
      pc := pc + 8
   end;
   wop('jal     ');
   write(obj, ' r31, ');
   wname(o);
   writeln(obj);
   pc := pc + 4
end;

{ the address of label n into register p }
procedure gla(p, n: integer);
begin
   wop('lui     ');
   write(obj, ' r', p:1, ', %hi(');
   wglob(n);
   writeln(obj, ')');
   wop('addi    ');
   write(obj, ' r', p:1, ', r', p:1, ', %lo(');
   wglob(n);
   writeln(obj, ')');
   pc := pc + 8
end;

{ the data label of real constant i }
function greallab(i: integer): integer;
var
   n: integer;
begin
   if reals[i].lab = 0 then begin
      n := gnewlabel;
      writeln(obj, '        .data');
      writeln(obj, '        .p2align 2');
      wglob(n);
      writeln(obj, ':');
      with reals[i] do
         writeln(obj, '        .byte ',
                 c0 mod 256:1, ', ', c0 div 256:1, ', ',
                 c1 mod 256:1, ', ', c1 div 256:1, ', ',
                 c2 mod 256:1, ', ', c2 div 256:1, ', ',
                 c3 mod 256:1, ', ', c3 div 256:1);
      writeln(obj, '        .text');
      reals[i].lab := n
   end;
   greallab := reals[i].lab
end;

{ a real x into a pair }
procedure grealload(var x: item);
var
   p, t, k: integer;
begin
   if x.mode = mconst then begin
      p := getpair;
      gla(p, greallab(x.val));
      emitld('ldw     ', p + 1, p, 4);
      emitld('ldw     ', p, p, 0)
   end else if x.mode = mglob then begin
      p := getpair;
      gla(p, x.adr);
      emitld('ldw     ', p + 1, p, 4);
      emitld('ldw     ', p, p, 0)
   end else if x.mode = mlocal then begin
      p := getpair;
      if x.lev = level then
         t := 30
      else begin
         emitld('ldw     ', p, 30, offsl);
         for k := 1 to level - x.lev - 1 do
            emitld('ldw     ', p, p, offsl);
         t := p
      end;
      memop(true, 'ldw     ', p + 1, t, x.adr + 4);
      memop(true, 'ldw     ', p, t, x.adr)
   end else begin  { mind }
      t := x.r;
      freereg(t);
      p := getpair;
      memop(true, 'ldw     ', p + 1, t, x.adr + 4);
      memop(true, 'ldw     ', p, t, x.adr)
   end;
   x.r := p;
   x.mode := mreg;
   x.pk := false
end;

{ x into a register (a pair, for a real) }
procedure gload(var x: item);
var
   r: integer;
   ld, st: opname;
begin
   ldst(x, ld, st);
   if isreal(x) and (x.mode <> mreg) then
      grealload(x)
   else if x.mode = mconst then begin
      r := getreg;
      loadimm(r, x.val);
      x.r := r
   end else if x.mode = mglob then begin
      r := getreg;
      wop('lui     ');
      write(obj, ' r', r:1, ', %hi(');
      wglob(x.adr);
      writeln(obj, ')');
      wop(ld);
      write(obj, ' r', r:1, ', r', r:1, '+%lo(');
      wglob(x.adr);
      writeln(obj, ')');
      pc := pc + 8;
      x.r := r
   end else if x.mode = mlocal then begin
      if x.lev = level then begin
         r := getreg;
         memop(true, ld, r, 30, x.adr)
      end else begin
         r := gbase(x.lev);
         memop(true, ld, r, r, x.adr)
      end;
      x.r := r
   end else if x.mode = mind then
      memop(true, ld, x.r, x.r, x.adr);
   x.mode := mreg;
   x.pk := false
end;

{ the address of variable x into a register }
procedure gaddr(var x: item);
var
   r: integer;
begin
   if x.mode = mglob then begin
      r := getreg;
      wop('lui     ');
      write(obj, ' r', r:1, ', %hi(');
      wglob(x.adr);
      writeln(obj, ')');
      wop('addi    ');
      write(obj, ' r', r:1, ', r', r:1, ', %lo(');
      wglob(x.adr);
      writeln(obj, ')');
      pc := pc + 8;
      x.r := r
   end else if x.mode = mlocal then begin
      if x.lev = level then begin
         r := getreg;
         addimm(r, 30, x.adr)
      end else begin
         r := gbase(x.lev);
         addimm(r, r, x.adr)
      end;
      x.r := r
   end else if x.mode = mind then
      addimm(x.r, x.r, x.adr)
   else if x.mode = mtemp then begin
      r := getreg;
      addimm(r, 29, depth - x.adr);
      x.r := r
   end;
   x.mode := mreg
end;

{ the address of x into register d (2 to 10), outside the stack of
  registers; x's own register, if any, is not freed }
procedure gaddrto(d: integer; var x: item);
var
   k: integer;
begin
   if x.mode = mglob then begin
      wop('lui     ');
      write(obj, ' r', d:1, ', %hi(');
      wglob(x.adr);
      writeln(obj, ')');
      wop('addi    ');
      write(obj, ' r', d:1, ', r', d:1, ', %lo(');
      wglob(x.adr);
      writeln(obj, ')');
      pc := pc + 8
   end else if x.mode = mlocal then begin
      if x.lev = level then
         addimm(d, 30, x.adr)
      else begin
         emitld('ldw     ', d, 30, offsl);
         for k := 1 to level - x.lev - 1 do
            emitld('ldw     ', d, d, offsl);
         addimm(d, d, x.adr)
      end
   end else if x.mode = mind then
      addimm(d, x.r, x.adr)
   else if x.mode = mtemp then
      addimm(d, 29, depth - x.adr)
end;

{ register r := the run-time's view of file f: in Turbo mode past TP's
  record, which the file variable begins with (docs/plans/swag.md, S5) }
procedure gfaddr(r: integer; var f: item);
begin
   gaddrto(r, f);
   if turbo then addimm(r, r, tprec)
end;

{ free x's register, if it holds one }
procedure gfree(var x: item);
begin
   gfreeval(x)
end;

{ x is a variable parameter's slot: make it the variable }
procedure gderef(var x: item);
var
   t: integer;
begin
   t := x.typ;
   x.typ := tnil;          { the slot holds an address, whatever x's
                             type }
   gload(x);
   x.typ := t;
   x.mode := mind;
   x.adr := 0
end;

{ x := y, reals, freeing what both held }
procedure grealstore(var x, y: item);
var
   t: integer;
begin
   gload(y);
   if x.mode = mglob then begin
      t := getreg;
      gla(t, x.adr);
      emitst('stw     ', t, 0, y.r);
      emitst('stw     ', t, 4, y.r + 1);
      freereg(t)
   end else if x.mode = mlocal then begin
      if x.lev = level then t := 30 else t := gbase(x.lev);
      memop(false, 'stw     ', y.r, t, x.adr);
      memop(false, 'stw     ', y.r + 1, t, x.adr + 4);
      if t <> 30 then freereg(t)
   end else begin
      memop(false, 'stw     ', y.r, x.r, x.adr);
      memop(false, 'stw     ', y.r + 1, x.r, x.adr + 4)
   end;
   freepair(y.r);
   if x.mode = mind then freereg(x.r)
end;

{ x := y, freeing what both held }
procedure gstore(var x, y: item);
var
   r, t: integer;
   ld, st: opname;
begin
   ldst(x, ld, st);
   if isreal(x) then
      grealstore(x, y)
   else begin
   if (y.mode = mconst) and (y.val = 0) then
      r := 0
   else begin
      gload(y);
      r := y.r
   end;
   if x.mode = mglob then begin
      t := getreg;
      wop('lui     ');
      write(obj, ' r', t:1, ', %hi(');
      wglob(x.adr);
      writeln(obj, ')');
      wop(st);
      write(obj, ' r', t:1, '+%lo(');
      wglob(x.adr);
      writeln(obj, '), r', r:1);
      pc := pc + 8;
      freereg(t)
   end else if x.mode = mlocal then begin
      if x.lev = level then
         memop(false, st, r, 30, x.adr)
      else begin
         t := gbase(x.lev);
         memop(false, st, r, t, x.adr);
         freereg(t)
      end
   end else if x.mode = mind then
      memop(false, st, r, x.r, x.adr);
   if r <> 0 then freereg(r);
   if x.mode = mind then freereg(x.r)
   end
end;

{ ---------------------------------------------------------- operators }

{ a run-time error: code, at the line of the last symbol taken in
  (prevline; symline is already the next one's, which may be on the
  line after the statement) }
procedure grterror(code: integer);
begin
   loadimm(3, code);
   loadimm(4, prevline);
   gcallrt('p7_err  ')
end;

{ r := r - lo, then a run-time error unless 0 <= r < n }
procedure grange(r, lo, n, code: integer);
var
   lab: integer;
begin
   if lo <> 0 then addimm(r, r, -lo);
   loadimm(1, n);
   lab := gnewlabel;
   emitb('bltu    ', r, 1, lab);
   grterror(code);
   glabel(lab)
end;

{ a run-time error unless lo <= x <= hi; x loaded, and kept }
procedure gcheck(var x: item; lo, hi: integer);
var
   lab, lab2: integer;
   wide: boolean;
begin
   if rangecheck then begin
      { hi - lo + 1 overflows when the range is wider than maxint }
      wide := false;
      if lo <= 0 then
         if hi >= maxint + lo then wide := true;
      lab := gnewlabel;
      if wide then begin
         lab2 := gnewlabel;
         loadimm(1, lo);
         emitb('blt     ', x.r, 1, lab2);
         loadimm(1, hi);
         emitb('bge     ', 1, x.r, lab);
         glabel(lab2);
         grterror(5)
      end else begin
         if lo <> 0 then addimm(2, x.r, -lo)
         else emitr('add     ', 2, x.r, 0);
         loadimm(1, hi - lo + 1);
         emitb('bltu    ', 2, 1, lab);
         grterror(5)
      end;
      glabel(lab)
   end
end;

{ a run-time error (integer overflow) when r2 is negative }
procedure govfneg;
var
   lab: integer;
begin
   lab := gnewlabel;
   emitb('bge     ', 2, 0, lab);
   grterror(19);
   glabel(lab)
end;

{ rd := ra op rb for + - *, an error if the result does not fit; rd is
  ra or a register free to clobber }
procedure garith(o: opname; d, a, b: integer);
var
   lab: integer;
begin
   if turbo and not qcheck then
      emitr(o, d, a, b)          { Turbo: no overflow checks, but $Q+ }
   else if o = 'mul     ' then begin
      emitr('mulh    ', 2, a, b);
      emitr('mul     ', d, a, b);
      emiti('srai    ', 1, d, 31);
      lab := gnewlabel;
      emitb('beq     ', 1, 2, lab);
      grterror(19);
      glabel(lab)
   end else begin
      emitr(o, 1, a, b);
      if o = 'add     ' then begin
         { overflow: the sum's sign differs from both operands' }
         emitr('xor     ', 2, 1, a);
         emitr('xor     ', d, 1, b)
      end else begin
         { overflow: the operands' signs differ, and the result's
           differs from the first's }
         emitr('xor     ', 2, a, b);
         emitr('xor     ', d, a, 1)
      end;
      emitr('and     ', 2, 2, d);
      emitr('add     ', d, 1, 0);
      govfneg
   end
end;

{ rd := ra + c, an error if it does not fit }
procedure gaddi(d, a, c: integer);
begin
   if turbo and not qcheck then
      addimm(d, a, c)            { Turbo: no overflow checks, but $Q+ }
   else begin
   addimm(1, a, c);
   if c > 0 then emitr('slt     ', 2, 1, a)
   else emitr('slt     ', 2, a, 1);
   emitr('add     ', d, 1, 0);
   emitr('sub     ', 2, 0, 2);
   govfneg
   end
end;

{ x := x op y, both integers or both booleans.  When x is in a register
  and y is not, y is loaded above it; otherwise (x a constant, or not
  yet loaded) x goes above y, and the result moves down into y's
  register. }
procedure gop(op: symbol; var x, y: item);
var
   lab: integer;
   swapped: boolean;
   o: opname;
begin
   if (x.mode = mreg) and (y.mode = mconst) and
      ((op = splus) or (op = sminus)) and fits12(y.val) and
      fits12(-y.val) then begin
      if y.val = 0 then
      else if op = splus then gaddi(x.r, x.r, y.val)
      else gaddi(x.r, x.r, -y.val)
   end else begin
      swapped := x.mode <> mreg;
      gload(y);
      if swapped then gload(x);
      if op = sdiv then begin
         lab := gnewlabel;
         emitb('bne     ', y.r, 0, lab);
         grterror(3);
         glabel(lab);
         if turbo and not qcheck then
            emitr('div     ', x.r, x.r, y.r)
         else begin
            { the one quotient too large, by -1: dividend, divisor and
              what the machine gives all negative }
            emitr('div     ', 1, x.r, y.r);
            emitr('and     ', 2, x.r, y.r);
            emitr('and     ', 2, 2, 1);
            emitr('add     ', x.r, 1, 0);
            govfneg
         end
      end else if (op = smod) and turbo then begin
         { Turbo: the remainder, the dividend's sign }
         lab := gnewlabel;
         emitb('bne     ', y.r, 0, lab);
         grterror(3);
         glabel(lab);
         emitr('rem     ', x.r, x.r, y.r)
      end else if op = smod then begin
         lab := gnewlabel;
         emitb('blt     ', 0, y.r, lab);
         grterror(2);
         glabel(lab);
         emitr('rem     ', x.r, x.r, y.r);
         lab := gnewlabel;
         emitb('bge     ', x.r, 0, lab);
         emitr('add     ', x.r, x.r, y.r);
         glabel(lab)
      end else begin
         o := 'add     ';
         if op = sminus then o := 'sub     '
         else if op = sstar then o := 'mul     '
         else if op = sand then o := 'and     '
         else if op = sor then o := 'or      '
         else if op = sxor then o := 'xor     '
         else if op = sshl then o := 'sll     '
         else if op = sshr then o := 'srl     '
         else if op = seql then o := 'seq     '
         else if op = sneq then o := 'sne     '
         else if op = slss then o := 'slt     '
         else if op = sleq then o := 'sle     '
         else if op = sgtr then o := 'sgt     '
         else if op = sgeq then o := 'sge     ';
         if (op = splus) or (op = sminus) or (op = sstar) then
            garith(o, x.r, x.r, y.r)
         else
            emitr(o, x.r, x.r, y.r)
      end;
      if swapped then begin
         emitr('add     ', y.r, x.r, 0);
         freereg(x.r);
         x.r := y.r
      end else
         freereg(y.r)
   end;
   x.mode := mreg
end;

{ ------------------------------------------------------ Turbo's units }

{ unit variable s of size bytes: its label, -s; defined here (the unit's
  own compilation) or only used }
function gunitvar(s, size: integer; define: boolean): integer;
begin
   if define then begin
      writeln(obj, '        .bss');
      writeln(obj, '        .p2align 2');
      write(obj, '        .globl ');
      wextname(s);
      writeln(obj);
      wextname(s);
      writeln(obj, ':');
      writeln(obj, '        .space ', size:1);
      writeln(obj, '        .text')
   end;
   gunitvar := -s
end;

{ a unit's typed constant s, its data to follow: its label, -s }
function gunitdata(s: integer): integer;
begin
   writeln(obj, '        .data');
   writeln(obj, '        .p2align 2');
   write(obj, '        .globl ');
   wextname(s);
   writeln(obj);
   wextname(s);
   writeln(obj, ':');
   gunitdata := -s
end;

{ the program's start: unit u's initialisation, routine s, called }
procedure gunitinit(s: integer);
begin
   wop('jal     ');
   write(obj, ' r31, ');
   wextname(s);
   writeln(obj);
   pc := pc + 4
end;

{ ------------------------------------------ Turbo's typed constants }

{ a typed constant's data begins, at label n }
procedure gdatabegat(n: integer);
begin
   if not quietdata then begin
      writeln(obj, '        .data');
      writeln(obj, '        .p2align 2');
      wglob(n);
      writeln(obj, ':')
   end
end;

{ the same, at a new label: that label }
function gdatabegin: integer;
var
   n: integer;
begin
   n := gnewlabel;
   gdatabegat(n);
   gdatabegin := n
end;

{ a used unit's typed constant: its value parsed, nothing emitted (the
  unit's own object has it) }
procedure gquietdata(on: boolean);
begin
   quietdata := on
end;

{ size bytes (1, 2 or 4) of value v, the lowest first }
procedure gdatum(size, v: integer);
var
   h, l, i: integer;
begin
   if not quietdata then begin
      split16(v, h, l);
      write(obj, '        .byte ', l mod 256:1);
      if size >= 2 then write(obj, ', ', l div 256:1);
      if size = 4 then
         write(obj, ', ', h mod 256:1, ', ', h div 256:1);
      for i := 5 to size do write(obj, ', 0');
      writeln(obj)
   end
end;

{ a set's elements as data, laid out as the generator's sets are:
  here element k at bit k mod 8 of byte k div 8 }
procedure gdataset(var bits: setbits);
var
   i, n, v: integer;
begin
   for i := 0 to setsize - 1 do begin
      v := 0;
      for n := 7 downto 0 do
         v := v * 2 + ord(bits[i * 8 + n]);
      gdatum(1, v)
   end
end;

{ n bytes of zero }
procedure gdataspace(n: integer);
begin
   if (n > 0) and not quietdata then
      writeln(obj, '        .space ', n:1)
end;

{ real constant i, as data }
procedure gdatareal(i: integer);
begin
   if not quietdata then
   with reals[i] do
      writeln(obj, '        .byte ',
              c0 mod 256:1, ', ', c0 div 256:1, ', ',
              c1 mod 256:1, ', ', c1 div 256:1, ', ',
              c2 mod 256:1, ', ', c2 div 256:1, ', ',
              c3 mod 256:1, ', ', c3 div 256:1)
end;

procedure gdataend;
begin
   if not quietdata then writeln(obj, '        .text')
end;

{ ------------------------------------------- Turbo's other routines }

{ halt(x): the files closed, the program ended with x as its status }
procedure ghalt(var x: item);
begin
   gload(x);
   emitr('add     ', 3, x.r, 0);
   freereg(x.r);
   gcallrt('p7_halt ')
end;

{ Turbo's RunError(x): run-time error x at this line }
procedure grunerror(var x: item);
begin
   gload(x);
   emitr('add     ', 3, x.r, 0);
   freereg(x.r);
   loadimm(4, prevline);
   gcallrt('p7_runer')
end;

{ randomize: seed (the RandSeed variable) from the clock }
procedure grandomize(var seed: item);
begin
   gaddrto(3, seed);
   gcallrt('p7_randz')
end;

{ random(n) (real false: n in a register, the result there too) or
  random (real: x becomes the real), seed the RandSeed variable;
  TP 5.5's generator }
procedure grandom(var seed, x: item; real: boolean);
begin
   gaddrto(3, seed);
   if real then begin
      gcallrt('p7_randr');
      x.r := getpair;
      emitr('add     ', x.r, 1, 0);
      emitr('add     ', x.r + 1, 2, 0)
   end else begin
      emitr('add     ', 4, x.r, 0);
      gcallrt('p7_rand ');
      emitr('add     ', x.r, 1, 0)
   end;
   x.mode := mreg;
   x.pk := false
end;

{ upcase(x), x a char: a to z made capitals (ASCII) }
procedure gupcase(var x: item);
begin
   gload(x);
   emiti('addi    ', 1, x.r, -97);
   emiti('sltiu   ', 1, 1, 26);
   emiti('slli    ', 1, 1, 5);
   emitr('sub     ', x.r, x.r, 1)
end;

{ x reduced to type t's width: Turbo's integer, word, byte and shortint
  live in registers as their own values, so a result worked in 32 bits
  is cut and extended again }
procedure gnorm(var x: item; t: integer);
var
   n: integer;
   neg: boolean;
begin
   n := typs[t].size;
   neg := typs[t].lo < 0;
   if x.mode = mconst then begin
      { only a load can follow; the front end folds its constants }
      gload(x)
   end else
      gload(x);
   if n = 1 then begin
      if neg then begin
         emiti('slli    ', x.r, x.r, 24);
         emiti('srai    ', x.r, x.r, 24)
      end else
         emiti('andi    ', x.r, x.r, 255)
   end else if n = 2 then begin
      emiti('slli    ', x.r, x.r, 16);
      if neg then emiti('srai    ', x.r, x.r, 16)
      else emiti('srli    ', x.r, x.r, 16)
   end
end;

{ BP 7's Include (o p7_sadd) or Exclude (p7_sdel): set s, a variable,
  element e loaded }
procedure gsetelem(o: opname; var s, e: item);
begin
   gaddrto(3, s);
   emitr('add     ', 4, e.r, 0);
   loadimm(5, prevline);
   gcallrt(o);
   freereg(e.r);
   gfree(s)
end;

{ BP 7's break or continue: to label lab, the stack popped back to depth
  d, the loop's own (a with's slot inside it gone) }
procedure gloopjump(lab, d: integer);
begin
   if depth > d then addimm(29, 29, depth - d);
   gjump(lab)
end;

{ BP 7's $Q+: x, worked in 32 bits, must fit type t's width (an
  integer's 16 bits): else the overflow error }
procedure gnormq(var x: item; t: integer);
var
   lab: integer;
   y: item;
begin
   gload(x);
   y := x;
   y.r := getreg;
   emitr('add     ', y.r, x.r, 0);
   gnorm(y, t);
   lab := gnewlabel;
   emitb('beq     ', y.r, x.r, lab);
   grterror(19);
   glabel(lab);
   freereg(y.r)
end;

{ x := not x, bit by bit (Turbo) }
procedure gbitnot(var x: item);
begin
   gload(x);
   emitr('sub     ', x.r, 0, x.r);
   emiti('addi    ', x.r, x.r, -1)
end;

{ Turbo's hi (code 18), lo (19) and swap (20) of x }
procedure gbyteop(code: integer; var x: item);
begin
   gload(x);
   if code = 18 then begin
      emiti('srli    ', x.r, x.r, 8);
      emiti('andi    ', x.r, x.r, 255)
   end else if code = 19 then
      emiti('andi    ', x.r, x.r, 255)
   else begin
      emiti('andi    ', 1, x.r, 255);
      emiti('slli    ', 1, 1, 8);
      emiti('srli    ', 2, x.r, 8);
      emiti('andi    ', 2, 2, 255);
      emitr('or      ', x.r, 1, 2)
   end
end;

{ inc(x, n) (up) or dec(x, n): x is the variable's address in x.r
  (mode mind, adr 0), n a constant or a register above it; the store
  wraps the result to x's width.  With $R+ the result is checked to be
  in lo..hi, unless hi is less than lo }
procedure gincrc(var x, n: item; up: boolean; lo, hi: integer);
var
   t: integer;
   ld, st: opname;
   y: item;
begin
   ldst(x, ld, st);
   t := getreg;
   memop(true, ld, t, x.r, 0);
   if n.mode = mconst then begin
      if up then addimm(t, t, n.val) else addimm(t, t, -n.val)
   end else begin
      if up then emitr('add     ', t, t, n.r)
      else emitr('sub     ', t, t, n.r)
   end;
   if lo <= hi then begin
      y := x;
      y.mode := mreg;
      y.r := t;
      gcheck(y, lo, hi)
   end;
   memop(false, st, t, x.r, 0);
   freereg(t);
   if n.mode <> mconst then freereg(n.r);
   freereg(x.r)
end;

{ r := -r; the one integer with no negative of its own is an overflow,
  and the only one whose sign -r and r share }
procedure gnegr(r: integer);
begin
   if turbo and not qcheck then
      emitr('sub     ', r, 0, r)
   else begin
      emitr('sub     ', 1, 0, r);
      emitr('and     ', 2, 1, r);
      emitr('add     ', r, 1, 0);
      govfneg
   end
end;

procedure gneg(var x: item);
begin
   gload(x);
   gnegr(x.r)
end;

procedure gnot(var x: item);
begin
   gload(x);
   emiti('xori    ', x.r, x.r, 1)
end;

procedure gabs(var x: item);
var
   lab: integer;
begin
   gload(x);
   lab := gnewlabel;
   emitb('bge     ', x.r, 0, lab);
   gnegr(x.r);
   glabel(lab)
end;

procedure gsqr(var x: item);
begin
   gload(x);
   garith('mul     ', x.r, x.r, x.r)
end;

procedure godd(var x: item);
begin
   gload(x);
   emiti('andi    ', x.r, x.r, 1)
end;

{ succ and pred: x + v, which must stay in lo..hi (integer: must fit) }
procedure gaddconst(var x: item; v: integer; int: boolean;
                    lo, hi: integer);
begin
   gload(x);
   if int then
      gaddi(x.r, x.r, v)
   else begin
      addimm(x.r, x.r, v);
      gcheck(x, lo, hi)
   end
end;

{ -------------------------------------------------------------- jumps }

{ to lab unless x (a boolean) is true }
procedure gfjump(var x: item; lab: integer);
var
   k: integer;
begin
   if x.mode = mconst then begin
      if x.val = 0 then gjump(lab)
   end else begin
      gload(x);
      k := gnewlabel;
      emitb('bne     ', x.r, 0, k);
      gjump(lab);
      glabel(k);
      freereg(x.r)
   end
end;

{ back to lab, emitted at labpc, unless x is true }
procedure gbackfjump(var x: item; lab, labpc: integer);
var
   k: integer;
begin
   if x.mode = mconst then begin
      if x.val = 0 then gjump(lab)
   end else begin
      gload(x);
      if labpc - (pc + 4) >= -4000 then
         emitb('beq     ', x.r, 0, lab)
      else begin
         k := gnewlabel;
         emitb('bne     ', x.r, 0, k);
         gjump(lab);
         glabel(k)
      end;
      freereg(x.r)
   end
end;

{ case: to lab if register r holds v.  The arm is not yet emitted, so
  the branch is a short one around a jal, as gfjump's is }
procedure gcasetest(r, v, lab: integer);
var
   k: integer;
begin
   k := gnewlabel;
   if v = 0 then
      emitb('bne     ', r, 0, k)
   else begin
      loadimm(1, v);
      emitb('bne     ', r, 1, k)
   end;
   gjump(lab);
   glabel(k)
end;

{ Turbo's case range lo..hi.  hi - lo + 1, and -lo, overflow in this
  compiler when the span does not fit or lo is -maxint-1: two signed
  comparisons then, done at run time.  (lo < -maxint, not
  lo = -maxint - 1: p7 cannot fold -maxint - 1, and builds itself) }
procedure gcaserange(r, lo, hi, lab: integer);
var
   t, k: integer;
   wide: boolean;
begin
   wide := lo < -maxint;
   if not wide then
      if lo <= 0 then
         if hi >= maxint + lo then wide := true;
   k := gnewlabel;
   if wide then begin
      loadimm(1, lo);
      emitb('blt     ', r, 1, k);
      loadimm(1, hi);
      emitb('blt     ', 1, r, k);
      gjump(lab)
   end else begin
      t := getreg;
      addimm(1, r, -lo);
      loadimm(t, hi - lo + 1);
      emitb('bgeu    ', 1, t, k);
      gjump(lab);
      freereg(t)
   end;
   glabel(k)
end;

procedure gcaseerror;
begin
   grterror(1)
end;

{ for: x the control variable, a the initial value and b the final, both
  loaded, b above a.  Skips to lend if the loop runs no times; else sets
  x and leaves the final value in a's register. }
procedure gforbegin(var x, a, b: item; up: boolean; lend: integer;
                    check: boolean; lo, hi: integer);
var
   k: integer;
   ld, st: opname;
begin
   k := gnewlabel;
   if up then emitb('bge     ', b.r, a.r, k)
   else emitb('bge     ', a.r, b.r, k);
   gjump(lend);
   glabel(k);
   if check then begin
      gcheck(a, lo, hi);
      gcheck(b, lo, hi)
   end;
   { the same store as the increment: the variable's width and, for a
     unit variable, its name.  a stays live }
   ldst(x, ld, st);
   if x.mode = mglob then begin
      wop('lui     ');
      write(obj, ' r1, %hi(');
      wglob(x.adr);
      writeln(obj, ')');
      wop(st);
      write(obj, ' r1+%lo(');
      wglob(x.adr);
      writeln(obj, '), r', a.r:1);
      pc := pc + 8
   end else
      memop(false, st, a.r, 30, x.adr);
   emitr('add     ', a.r, b.r, 0);
   freereg(b.r)
end;

{ for, after the body: the final value is in a's register }
procedure gforend(var x, a: item; up: boolean; ltop, lend: integer);
var
   t: item;
   ld, st: opname;
begin
   t := x;
   gload(t);
   emitb('beq     ', t.r, a.r, lend);
   if up then emiti('addi    ', t.r, t.r, 1)
   else emiti('addi    ', t.r, t.r, -1);
   { as wide as the variable (Turbo's are narrower), a unit's by name }
   ldst(x, ld, st);
   if x.mode = mglob then begin
      wop('lui     ');
      write(obj, ' r1, %hi(');
      wglob(x.adr);
      writeln(obj, ')');
      wop(st);
      write(obj, ' r1+%lo(');
      wglob(x.adr);
      writeln(obj, '), r', t.r:1);
      pc := pc + 8
   end else
      memop(false, st, t.r, 30, x.adr);
   gjump(ltop);
   glabel(lend);
   freereg(t.r);
   freereg(a.r)
end;

{ -------------------------------------------------------------- calls }

{ before a Pascal call: push the registers in use }
procedure gspill(var save, mark: integer);
var
   i, pads, p: integer;
begin
   pads := 0;
   p := 1;
   for i := 0 to rh - 1 do begin
      if ispad[i] then pads := pads + p;
      p := p * 2
   end;
   save := rh + 64 * pads;    { the slots, and which of them were pads }
   if rh > 0 then begin
      addimm(29, 29, -4 * rh);
      depth := depth + 4 * rh;
      for i := 0 to rh - 1 do emitst('stw     ', 29, 4 * i, rfirst + i)
   end;
   mark := depth;
   rh := 0
end;

{ the stack as it was at mark: set temporaries made since are gone }
procedure grelease(mark: integer);
begin
   if depth > mark then begin
      addimm(29, 29, depth - mark);
      depth := mark
   end
end;

function gtempmark: integer;
begin
   gtempmark := depth
end;

{ a set temporary, uninitialised }
{ a temporary of n bytes on the stack, released with the statement }
procedure gtempn(var x: item; n: integer);
begin
   n := (n + 3) div 4 * 4;
   addimm(29, 29, -n);
   depth := depth + n;
   x.mode := mtemp;
   x.adr := depth;
   x.r := 0;
   x.pk := false
end;

procedure gtemp(var x: item);
begin
   gtempn(x, 32)
end;

{ ------------------------------------------------- Turbo's strings }

{ A Turbo string is a length byte and up to 255 characters.  A string
  value that is not a variable's is made in a 256-byte temporary (t,
  typed by the front end); the operations are run-time routines. }

{ t := a string of the one character in register x.r }
procedure gstrchar(var x, t: item);
begin
   gtempn(t, 256);
   gaddrto(1, t);
   emiti('addi    ', 2, 0, 1);
   emitst('stb     ', 1, 0, 2);
   emitst('stb     ', 1, 1, x.r);
   freereg(x.r)
end;

{ t := the n characters at x (a packed array of char) as a string }
procedure gstrarr(var x, t: item; n: integer);
begin
   gtempn(t, 256);
   gaddrto(3, t);
   gaddrto(4, x);
   loadimm(5, n);
   gcallrt('p7_sarr ');
   gfree(x)
end;

{ t := the empty string, as data }
procedure gstrempty(var t: item);
var
   n: integer;
begin
   n := gdatabegin;
   gdatum(1, 0);
   gdataend;
   t.mode := mglob;
   t.adr := n;
   t.r := 0;
   t.pk := false
end;

{ x := x + y: into x if it is a temporary, else into a new one }
procedure gstrcat(var x, y: item);
var
   d: item;
begin
   if x.mode = mtemp then d := x else gtempn(d, 256);
   gaddrto(3, d);
   gaddrto(4, x);
   gaddrto(5, y);
   gcallrt('p7_scat ');
   gfree(y);
   gfree(x);
   x := d
end;

{ x := (x op y), two strings, or (charx true) the char in x.r and the
  string y }
procedure gstrcmp(op: symbol; var x, y: item; charx: boolean);
var
   z: item;
begin
   { a char constant was never loaded }
   if not charx then gaddrto(3, x)
   else if x.mode = mconst then loadimm(3, x.val)
   else emitr('add     ', 3, x.r, 0);
   gaddrto(4, y);
   if charx then gcallrt('p7_ccmp ') else gcallrt('p7_tcmp ');
   gfree(y);
   if not charx then gfree(x)
   else if x.mode <> mconst then freereg(x.r);
   x.r := getreg;
   emitr('add     ', x.r, 1, 0);
   x.mode := mreg;
   x.pk := false;
   z.mode := mconst;
   z.typ := x.typ;
   z.val := 0;
   z.lev := 0;
   z.adr := 0;
   z.r := 0;
   z.pk := false;
   gop(op, x, z)
end;

{ x := y, strings, x holding at most n characters }
procedure gstrasg(var x, y: item; n: integer);
begin
   gaddrto(3, x);
   loadimm(4, n);
   gaddrto(5, y);
   gcallrt('p7_sasg ');
   gfree(y);
   gfree(x)
end;

{ a string parameter's value, copied into its frame place local from
  the address in its parameter word slot }
procedure gstrcopyin(slot, local, n: integer);
begin
   addimm(3, 30, local);
   loadimm(4, n);
   memop(true, 'ldw     ', 5, 30, slot);
   gcallrt('p7_sasg ')
end;

{ write(f, x: w), x a string, w loaded }
procedure gwrtstr(var x, w, f: item);
begin
   gaddrto(3, x);
   emitr('add     ', 4, w.r, 0);
   gfaddr(5, f);
   gcallrt('p7_wrt  ');
   freereg(w.r);
   gfree(x)
end;

{ read(f, x), x a string variable of at most n characters }
procedure gfilestr(var f, x: item; n: integer);
begin
   gfaddr(3, f);
   gaddrto(4, x);
   loadimm(5, n);
   gcallrt('p7_rdt  ');
   gfree(x)
end;

{ x := copy(x, i, n), i and n loaded above x }
procedure gstrcopy(var x, i, n: item);
var
   d: item;
begin
   gtempn(d, 256);
   gaddrto(3, d);
   gaddrto(4, x);
   emitr('add     ', 5, i.r, 0);
   emitr('add     ', 6, n.r, 0);
   gcallrt('p7_copy ');
   freereg(n.r);
   freereg(i.r);
   gfree(x);
   x := d
end;

{ x := pos(x, y), strings }
procedure gstrpos(var x, y: item);
begin
   gaddrto(3, x);
   gaddrto(4, y);
   gcallrt('p7_pos  ');
   gfree(y);
   gfree(x);
   x.r := getreg;
   emitr('add     ', x.r, 1, 0);
   x.mode := mreg;
   x.pk := false
end;

{ insert(x, s, i): s a variable of at most n characters, i loaded }
procedure gstrins(var x, s, i: item; n: integer);
begin
   gaddrto(3, x);
   gaddrto(4, s);
   loadimm(5, n);
   emitr('add     ', 6, i.r, 0);
   gcallrt('p7_ins  ');
   freereg(i.r);
   gfree(s);
   gfree(x)
end;

{ delete(s, i, n), i and n loaded }
procedure gstrdel(var s, i, n: item);
begin
   gaddrto(3, s);
   emitr('add     ', 4, i.r, 0);
   emitr('add     ', 5, n.r, 0);
   gcallrt('p7_del  ');
   freereg(n.r);
   freereg(i.r);
   gfree(s)
end;

{ str(x: w: d, s): x an integer (w loaded, d unused) or a real pair (w
  and d loaded), s a variable of at most n characters }
procedure gstrstr(var x, w, d, s: item; n: integer; real: boolean);
begin
   if real then begin
      emitr('add     ', 3, x.r, 0);
      emitr('add     ', 4, x.r + 1, 0);
      emitr('add     ', 5, w.r, 0);
      emitr('add     ', 6, d.r, 0);
      gaddrto(7, s);
      loadimm(8, n);
      gcallrt('p7_strr ')
   end else begin
      emitr('add     ', 3, x.r, 0);
      emitr('add     ', 4, w.r, 0);
      gaddrto(5, s);
      loadimm(6, n);
      gcallrt('p7_stri ')
   end;
   gfree(s);
   if real then freereg(d.r);
   freereg(w.r);
   if real then freepair(x.r) else freereg(x.r)
end;

{ val(s, v, c): each an address in a register (mode mind, adr 0), in
  that order; v takes the number as wide as its type, c the position
  of the first wrong character or 0 }
procedure gval(var s, v, c: item; real: boolean);
var
   ld, st: opname;
   w: item;
begin
   { the run-time writes the code as a word: into a scratch word,
     then into c as wide as c is (an integer is two bytes) }
   gtempn(w, 4);
   gaddrto(3, s);
   gaddrto(4, w);
   if real then gcallrt('p7_valr ') else gcallrt('p7_vali ');
   { the code first, then the value, as Turbo stores them: val(s, i, i)
     leaves the value }
   emitr('add     ', 6, 1, 0);
   emitr('add     ', 7, 2, 0);
   gaddrto(1, w);
   emitld('ldw     ', 1, 1, 0);
   ldst(c, ld, st);
   emitst(st, c.r, 0, 1);
   if real then begin
      emitst('stw     ', v.r, 0, 6);
      emitst('stw     ', v.r, 4, 7)
   end else begin
      ldst(v, ld, st);
      emitst(st, v.r, 0, 6)
   end;
   freereg(c.r);
   freereg(v.r);
   gfree(s)
end;

{ ---------------------------------------------- Turbo's file routines }

{ o(f, s): s a Turbo string (assign, rename) }
procedure gfilestr2(o: opname; var f, s: item);
begin
   gfaddr(3, f);
   gaddrto(4, s);
   gcallrt(o);
   gfree(s)
end;

{ o(f, n), n loaded (seek) }
procedure gfileint(o: opname; var f, n: item);
begin
   gfaddr(3, f);
   emitr('add     ', 4, n.r, 0);
   gcallrt(o);
   freereg(n.r)
end;

{ o(f, x): x a variable, by its address (a typed file's read and
  write) }
procedure gfilevar(o: opname; var f, x: item);
begin
   gfaddr(3, f);
   gaddrto(4, x);
   gcallrt(o);
   gfree(x)
end;

{ reset or rewrite of an untyped file, its record size n loaded }
procedure gfileopenr(o: opname; var f, n: item);
begin
   gfaddr(3, f);
   emitr('add     ', 4, n.r, 0);
   loadimm(5, 0);
   gcallrt(o);
   freereg(n.r)
end;

{ blockread or blockwrite(f, x, n, got): x's address in a register, n
  loaded, got a variable's address (mode mind) or the constant 0 }
procedure gblock(o: opname; var f, x, n, got: item);
var
   w: item;
   ld, st: opname;
begin
   { the run-time writes the count as a word: into a scratch word,
     then into got as wide as got is (a word is two bytes) }
   if got.mode <> mconst then gtempn(w, 4);
   gfaddr(3, f);
   emitr('add     ', 4, x.r, 0);
   emitr('add     ', 5, n.r, 0);
   if got.mode = mconst then emitr('add     ', 6, 0, 0)
   else gaddrto(6, w);
   gcallrt(o);
   if got.mode <> mconst then begin
      gaddrto(1, w);
      emitld('ldw     ', 1, 1, 0);
      ldst(got, ld, st);
      emitst(st, got.r, 0, 1);
      freereg(got.r)
   end;
   freereg(n.r);
   freereg(x.r)
end;

{ Turbo's ParamCount; ParamStr(x), x loaded, its string in a
  temporary }
procedure gparamcount(var x: item);
begin
   gcallrt('p7_pcnt ');
   x.r := getreg;
   emitr('add     ', x.r, 1, 0);
   x.mode := mreg;
   x.pk := false
end;

procedure gparamstr(var x: item);
var
   d: item;
begin
   gtempn(d, 256);
   gaddrto(3, d);
   emitr('add     ', 4, x.r, 0);
   gcallrt('p7_pstr ');
   freereg(x.r);
   x := d
end;

{ Turbo's IOResult }
procedure gioresult(var x: item);
begin
   gcallrt('p7_iores');
   x.r := getreg;
   emitr('add     ', x.r, 1, 0);
   x.mode := mreg;
   x.pk := false
end;

{ $I+: after an I/O operation, its error ends the program }
procedure giochk;
begin
   loadimm(3, prevline);
   gcallrt('p7_iochk')
end;

{ a string function's result: a temporary made before the call, its
  address the hidden last argument word }
procedure gstrresult(var t: item);
begin
   gtempn(t, 256)
end;

procedure gstrarg(var t: item);
var
   r: integer;
begin
   r := getreg;
   gaddrto(r, t)
end;


{ the static link for a routine whose body is at level body, into r2 }
procedure gstatlink(body: integer);
var
   k: integer;
begin
   if level = body - 1 then
      emitr('add     ', 2, 30, 0)
   else begin
      emitld('ldw     ', 2, 30, offsl);
      for k := 1 to level - body do emitld('ldw     ', 2, 2, offsl)
   end
end;

{ more than half of the expression registers are in use }
function gtight: boolean;
begin
   gtight := rh > 8
end;

{ what gspill pushed, at depth mark, back into its registers, and the
  value or address x holds above them }
procedure gunspill(var x: item; save, mark: integer);
var
   i, p, pads: integer;
   pair, one: boolean;
begin
   pair := false;
   one := (x.mode = mreg) or (x.mode = mind);
   if one then one := x.r >= rfirst;
   if one and (x.mode = mreg) and (x.typ > 0) then pair := isreal(x);
   if one then emitr('add     ', 3, x.r, 0);
   if pair then emitr('add     ', 4, x.r + 1, 0);
   pads := save div 64;
   save := save mod 64;
   for i := 0 to save - 1 do begin
      memop(true, 'ldw     ', rfirst + i, 29, depth - mark + 4 * i);
      ispad[i] := odd(pads);
      pads := pads div 2
   end;
   rh := save;
   if one then begin
      if pair then p := getpair else p := getreg;
      emitr('add     ', p, 3, 0);
      if pair then emitr('add     ', p + 1, 4, 0);
      x.r := p
   end
end;

{ the argument words in registers stored in the temporary t, made for
  nw words the first time, after the n there.  An even number goes, so
  that a double's pair still starts at an even register }
procedure gargstore(var t: item; var n: integer; nw: integer);
var
   i, k: integer;
begin
   if n = 0 then gtempn(t, 4 * nw);
   k := rh div 2 * 2;
   for i := 0 to k - 1 do
      memop(false, 'stw     ', rfirst + i, 29,
            depth - t.adr + 4 * (n + i));
   n := n + k;
   if rh > k then begin
      emitr('add     ', rfirst, rfirst + k, 0);
      ispad[0] := false
   end;
   rh := rh - k
end;

{ the next call's first n argument words are in t }
procedure gargstored(var t: item; n: integer);
begin
   argmem := n;
   argadr := t.adr
end;

{ the arguments of a call when the first of them are in storage }
procedure gargsmem;
var
   i, n, more: integer;
begin
   n := argmem + rh;
   more := 0;
   if n > nargreg then more := 4 * (n - nargreg);
   { r1 and r2 may hold the code's address and the static link }
   loadimm(10, depth - argadr);
   emitr('add     ', 10, 10, 29);
   if more > 0 then begin
      loadimm(3, -more);
      emitr('add     ', 29, 29, 3)
   end;
   for i := nargreg to n - 1 do
      if i < argmem then begin
         emitld('ldw     ', 3, 10, 4 * i);
         emitst('stw     ', 29, 4 * (i - nargreg), 3)
      end else
         emitst('stw     ', 29, 4 * (i - nargreg),
                rfirst + i - argmem);
   { r10, the address, last }
   for i := 0 to nargreg - 1 do
      if i < argmem then emitld('ldw     ', 3 + i, 10, 4 * i)
      else if i < n then
         emitr('add     ', 3 + i, rfirst + i - argmem, 0);
   argmem := 0
end;

{ move the argument words, r11 up, into place for a call }
procedure gargs;
var
   i: integer;
begin
   if argmem > 0 then gargsmem
   else begin
   for i := 0 to rh - 1 do
      if i < nargreg then emitr('add     ', 3 + i, rfirst + i, 0);
   if rh > nargreg then begin
      addimm(29, 29, -4 * (rh - nargreg));
      for i := nargreg to rh - 1 do
         emitst('stw     ', 29, 4 * (i - nargreg), rfirst + i)
   end
   end
end;

{ after a call: drop the stacked arguments, the set temporaries made by
  the arguments, and restore what gspill pushed }
procedure gaftercall(n, save, mark: integer);
var
   i, pads: integer;
begin
   { not addimm for a large step: its scratch, r1, has the result }
   i := depth - mark;
   depth := mark;
   if n > nargreg then i := i + 4 * (n - nargreg);
   if fits12(i) then addimm(29, 29, i)
   else begin
      loadimm(3, i);
      emitr('add     ', 29, 29, 3)
   end;
   rh := 0;
   pads := save div 64;
   save := save mod 64;
   if save > 0 then begin
      for i := 0 to save - 1 do
         emitld('ldw     ', rfirst + i, 29, 4 * i);
      addimm(29, 29, 4 * save);
      depth := depth - 4 * save
   end;
   for i := 0 to save - 1 do begin
      ispad[i] := odd(pads);
      pads := pads div 2
   end;
   rh := save
end;

{ the code label of routine s }
procedure wproc(s: integer);
begin
   if syms[s].ext = 1 then wextname(s)
   else write(obj, '.Lp', syms[s].adr:1)
end;

{ a typed constant's pointer: the address of global variable adr, off
  bytes in, or of routine s's code when s > 0 }
procedure gdataaddr(adr, s, off: integer);
begin
   if not quietdata then begin
      write(obj, '        .word ');
      if s > 0 then wproc(s) else wglob(adr);
      if off <> 0 then write(obj, '+', off:1);
      writeln(obj)
   end
end;

{ call routine s, whose body is at level body, its argument words in
  r11 up }
procedure gcall(s, body, save, mark: integer);
var
   n: integer;
begin
   n := rh + argmem;
   gstatlink(body);
   gargs;
   wop('jal     ');
   write(obj, ' r31, ');
   wproc(s);
   writeln(obj);
   pc := pc + 4;
   gaftercall(n, save, mark)
end;

{ routine s is declared external (ext 1) or fortran (2): compiled
  elsewhere.  Here an external routine is a p7 routine of a segment,
  called by its name; there is no fortran linkage. }
procedure gextern(s: integer);
begin
   if syms[s].ext = 2 then error(107)
end;

{ a segment, or a Turbo unit's own compilation, begins: its name is
  the current identifier }
procedure gunitbegin;
begin
end;

procedure gunitend;
begin
end;

{ a function's result, into a register (a pair, for a real) }
procedure gresult(var x: item);
begin
   if isreal(x) then begin
      x.r := getpair;
      emitr('add     ', x.r, 1, 0);
      emitr('add     ', x.r + 1, 2, 0)
   end else begin
      x.r := getreg;
      emitr('add     ', x.r, 1, 0);
      { a Turbo function of a narrow type left its result in a word }
      x.mode := mreg;
      if typs[x.typ].size < scalarsize then gnorm(x, x.typ)
   end;
   x.mode := mreg;
   x.pk := false
end;

{ the frame offset of a function's result }
function gresultslot: integer;
begin
   gresultslot := offres
end;

{ the address of parameter word k of nw }
function gparadr(k, nw: integer): integer;
begin
   gparadr := offres - 4 * nw + 4 * k
end;

{ the first free frame offset below nw parameter words; locals grow
  down }
function gframestart(nw: integer): integer;
begin
   gframestart := offres - 4 * nw
end;

{ where parameter words go: a real's two start at an odd word number, so
  that in r11 up they are an even-odd pair; returns the word, updates
  k }
function gparword(var k: integer; words: integer;
                  real: boolean): integer;
begin
   if real and not odd(k) then k := k + 1;
   gparword := k;
   k := k + words
end;

{ the stack pointer is below the run-time's limit: stack overflow, not
  a fault (ISO always; Turbo under $S+) }
procedure gstackcheck;
var
   k: integer;
begin
   k := gnewlabel;
   wop('lui     ');
   writeln(obj, ' r1, %hi(p7_stacklim)');
   wop('ldw     ');
   writeln(obj, ' r1, r1+%lo(p7_stacklim)');
   pc := pc + 8;
   emitb('bgeu    ', 29, 1, k);
   { the run-time needs some stack to say so }
   emiti('addi    ', 29, 1, 0);
   grterror(25);
   glabel(k)
end;

procedure gprocentry(s, lab, nw, lowest: integer);
var
   k, f: integer;
begin
   f := -lowest;
   f := (f + 7) div 8 * 8;
   curframe := f;
   curdyn := 0;
   gcomment(s);
   writeln(obj, '.Lp', lab:1, ':');
   if syms[s].ext = 3 then begin
      write(obj, '        .globl ');
      wextname(s);
      writeln(obj);
      wextname(s);
      writeln(obj, ':')
   end;
   { a name for the symbol table, for memcheck and profiles to show }
   write(obj, 'pas_');
   for k := 0 to syms[s].len - 1 do write(obj, pool[syms[s].name + k]);
   writeln(obj, '_', lab:1, ':');
   emitst('stw     ', 29, -4, 31);
   emitst('stw     ', 29, -8, 30);
   emiti('addi    ', 30, 29, 0);
   addimm(29, 29, -f);
   if stackchk then
      { more than the whole stack: the subtraction may have passed 0,
        where the comparison would not see it }
      if f > 60000000 then begin
         emiti('addi    ', 29, 30, -16);
         grterror(25)
      end else gstackcheck;
   emitst('stw     ', 30, offsl, 2);
   for k := 0 to nw - 1 do
      if k < nargreg then
         memop(false, 'stw     ', 3 + k, 30, gparadr(k, nw))
      else begin
         memop(true, 'ldw     ', 2, 30, 4 * (k - nargreg));
         memop(false, 'stw     ', 2, 30, gparadr(k, nw))
      end
end;

procedure gprocexit(isfunc, real: boolean);
begin
   if isfunc then emitld('ldw     ', 1, 30, offres);
   if real then emitld('ldw     ', 2, 30, offres + 4);
   emiti('addi    ', 29, 30, 0);
   emitld('ldw     ', 31, 29, -4);
   emitld('ldw     ', 30, 29, -8);
   emiti('jalr    ', 0, 31, 0)
end;

{ main: called by crt0 as C, so it keeps r11..r30 for it; argc and argv
  arrive in r3 and r4, and go to p7_init with input and output }
procedure gmainentry(inlab, outlab: integer);
var
   i: integer;
begin
   { input and output; RandSeed and the other System variables are
     the run-time's }
   for i := 1 to 2 do
      if stdlab[i] <> 0 then begin
         writeln(obj, '        .bss');
         writeln(obj, '        .p2align 2');
         write(obj, '        .globl ');
         wglob(stdlab[i]);
         writeln(obj);
         wglob(stdlab[i]);
         writeln(obj, ':');
         if turbo then
            writeln(obj, '        .space ', stdsize + tprec:1)
         else
            writeln(obj, '        .space ', stdsize:1)
      end;
   writeln(obj, '        .text');
   writeln(obj, '        .globl main');
   writeln(obj, 'main:');
   addimm(29, 29, -80);
   emitst('stw     ', 29, 0, 31);
   emitst('stw     ', 29, 4, 30);
   for i := 0 to nregs - 1 do
      emitst('stw     ', 29, 8 + 4 * i, rfirst + i);
   emiti('addi    ', 30, 29, 80);
   curframe := 80;
   curdyn := 0;
   gla(5, inlab);
   gla(6, outlab);
   if turbo then begin
      addimm(5, 5, tprec);
      addimm(6, 6, tprec)
   end;
   gcallrt('p7_init ');
   if turbo then begin
      { Turbo's ways of writing; 2: its reals as the 8087's ($N+) }
      if n87 then loadimm(3, 3) else loadimm(3, 1);
      gcallrt('p7_mode ')
   end
end;

procedure gmainexit;
var
   i: integer;
begin
   gcallrt('p7_done ');
   emitld('ldw     ', 31, 29, 0);
   emitld('ldw     ', 30, 29, 4);
   for i := 0 to nregs - 1 do
      emitld('ldw     ', rfirst + i, 29, 8 + 4 * i);
   emitr('add     ', 1, 0, 0);
   addimm(29, 29, 80);
   emiti('jalr    ', 0, 31, 0)
end;

{ the last line of the output, after everything else or after the first
  error: how many errors there were (the scripts read "0 errors" as
  success) }
procedure gfinish(n: integer);
begin
   writeln(obj, '# p7: ', n:1, ' errors')
end;

{ a program-level variable of size bytes; its label }
function gglobal(size: integer): integer;
var
   n: integer;
begin
   n := gnewlabel;
   writeln(obj, '        .bss');
   writeln(obj, '        .p2align 2');
   wglob(n);
   writeln(obj, ':');
   writeln(obj, '        .space ', size:1);
   writeln(obj, '        .text');
   gglobal := n
end;

{ input (first) or output, size bytes: its label.  A program defines
  them (gmainentry), a segment uses its program's. }
function gstdfile(size: integer): integer;
var
   n: integer;
begin
   n := gnewlabel;
   if stdlab[1] = 0 then stdlab[1] := n else stdlab[2] := n;
   stdsize := size;
   gstdfile := n
end;

{ Turbo's RandSeed, size bytes: its label, p7_randseed, which the
  run-time defines, so a unit may use it without the program }
function gstdvar(size: integer): integer;
var
   n: integer;
begin
   n := gnewlabel;
   stdlab[3] := n;
   stdvsize := size;
   gstdvar := n
end;

{ Turbo's System variable k that the run-time keeps and reads: 1
  FileMode, 2 ExitProc, 3 ExitCode, 4 ErrorAddr, 5 InOutRes, 6
  HeapError; its storage is the run-time's }
function gcvar(k: integer): integer;
var
   n: integer;
begin
   n := gnewlabel;
   stdlab[3 + k] := n;
   gcvar := n
end;

{ run-time routine o (ChDir, MkDir, RmDir) given string s and the
  line }
procedure gstrrt(o: opname; var s: item);
begin
   gaddrto(3, s);
   loadimm(4, prevline);
   gcallrt(o);
   gfree(s)
end;

{ GetDir(d, s): d loaded, s a string variable of max characters }
procedure ggetdir(var d, s: item; max: integer);
begin
   emitr('add     ', 3, d.r, 0);
   freereg(d.r);
   gaddrto(4, s);
   loadimm(5, max);
   gcallrt('p7_gdir ');
   gfree(s)
end;

{ call run-time routine o with the top n registers as its arguments }
procedure gcallrtn(o: opname; n: integer);
var
   i: integer;
begin
   for i := 0 to n - 1 do
      emitr('add     ', 3 + i, rfirst + rh - n + i, 0);
   gcallrt(o);
   for i := 1 to n do freereg(rfirst + rh - 1)
end;


procedure ginit;
var
   i: integer;
begin
   rh := 0;
   labcnt := 0;
   pc := 0;
   depth := 0;
   argmem := 0;
   curdyn := 0;
   stdlab[1] := 0;
   stdlab[2] := 0;
   for i := 3 to 9 do stdlab[i] := 0;
   quietdata := false;
   asmblocks := 0;
   asmbol := true;
   writeln(obj, '# p7: ISO 7185 Pascal for SLOW-32');
   writeln(obj, '        .text')
end;

{ ------------------------------------------- what the target decides }

{ Real constants: the front end hands over a literal's exact decimal
  digits, realdig[1..realnd], and a power of ten; what goes in the
  realrec (four 16-bit pieces, c0 lowest) is the target's.  Here an IEEE
  754 binary64, which greallab emits as data. }

{ the double nearest realdig[1..realnd] * 10^e10, negated if neg: its
  entry in reals.  Exact (one correctly rounded operation) for up to 15
  significant digits and a power of ten up to 22; otherwise within a few
  units in the last place. }
{ the real constant v (not negative), negated if neg, as its IEEE
  double's four 16-bit pieces }
function encreal(v: real; neg: boolean): integer;
var
   m, f, l: real;
   i, e, ebits, h, l1, l0, c3: integer;
begin
   f := 0;
   ebits := 0;
   if (v <> 0) and (ebits = 0) then begin
      m := v;
      e := 0;
      while m >= 2 do begin
         m := m / 2;
         e := e + 1
      end;
      while m < 1 do begin
         m := m * 2;
         e := e - 1
      end;
      if e > 1023 then
         ebits := 2047
      else if e >= -1022 then begin
         ebits := e + 1023;
         f := (m - 1) * 4503599627370496.0       { 2^52 }
      end else begin
         { subnormal: v * 2^1074, an integer below 2^52 }
         f := v;
         for i := 1 to 1074 do f := f * 2
      end
   end;
   if ebits = 2047 then error(45);          { too large for a real }
   h := trunc(f / 4294967296.0);
   l := f - h * 4294967296.0;
   l1 := trunc(l / 65536.0);
   l0 := trunc(l - l1 * 65536.0);
   c3 := ebits * 16 + h div 65536;
   if neg then c3 := c3 + 32768;
   encreal := newreal(l0, l1, h mod 65536, c3)
end;

{ real constant i's value, on the host }
function decreal(i: integer): real;
var
   f, v, p16: real;
   e, k: integer;
begin
   { the power of two in a variable: FPC works an integer and a real
     constant in single precision }
   p16 := 65536;
   f := (reals[i].c3 mod 16) * p16 + reals[i].c2;
   f := f * p16 + reals[i].c1;
   f := f * p16 + reals[i].c0;
   e := (reals[i].c3 mod 32768) div 16;
   if e = 0 then begin
      v := f;
      for k := 1 to 1074 do v := v / 2
   end else begin
      v := 1 + f / 4503599627370496.0;
      if e >= 1023 then
         for k := 1 to e - 1023 do v := v * 2
      else
         for k := 1 to 1023 - e do v := v / 2
   end;
   if reals[i].c3 >= 32768 then v := -v;
   decreal := v
end;

{ Turbo's constant expressions: a op b, real constants (+ - * /),
  worked on the host, whose doubles are the machine's }
function gcrealop(op: symbol; a, b: integer): integer;
var
   x, y, z, big: real;
begin
   x := decreal(a);
   y := decreal(b);
   z := 0;
   { what would not fit is refused, and not worked here: the machine
     p7 runs on may stop at it }
   big := 1.79769313486231e308;
   if (op = splus) or (op = sminus) then begin
      if abs(x) > big - abs(y) then
         if ((x < 0) = (y < 0)) = (op = splus) then overflow
   end else if op = sstar then begin
      if abs(x) > 1 then
         if abs(y) > big / abs(x) then overflow
   end else if abs(y) < 1 then
      if abs(x) > big * abs(y) then overflow;
   if op = splus then z := x + y
   else if op = sminus then z := x - y
   else if op = sstar then z := x * y
   else begin
      if y = 0 then begin
         atprev;
         error(44)
      end;
      z := x / y
   end;
   gcrealop := encreal(abs(z), z < 0)
end;

{ Turbo's constant trunc (rnd false) or round of real constant i }
function gcrealtoint(i: integer; rnd: boolean): integer;
var
   x, half: real;
   r: integer;
begin
   x := decreal(i);
   half := 0.5;
   if not rnd then half := 1;
   { what is past the half decides: x + 0.5 is rounded itself }
   if (x >= 2147483647.0 + half) or (x <= -2147483648.0 - half) then
      overflow;
   r := trunc(x);
   if rnd then
      if x - r >= half then r := r + 1
      else if r - x >= half then r := r - 1;
   gcrealtoint := r
end;

{ real constant i without its sign }
function gcrealabs(i: integer): integer;
begin
   if reals[i].c3 >= 32768 then
      gcrealabs := newreal(reals[i].c0, reals[i].c1, reals[i].c2,
                           reals[i].c3 - 32768)
   else
      gcrealabs := i
end;

{ the real literal realdig[1..realnd] times ten to e10, negated if neg:
  the nearest double, ties to even, as IEEE 754 has it.  Worked exactly,
  in numbers of 16-bit limbs (32-bit integers are all ISO promises):
  value = num / den, scaled by 2^s until 2^53 <= num / den < 2^54, then
  54 quotient bits and the remainder decide the rounding.  A subnormal
  is redone at the fixed scale 2^1075. }
function gcreal(neg: boolean; e10: integer): integer;
const
   bigmax = 200;                { limbs: 3,200 bits, past the need }
type
   big = record
            n: integer;         { limbs in use; d[0] the lowest }
            d: array [0..bigmax] of integer
         end;
var
   num, den, t, q: big;
   first, nd, s, ebits, c3, k: integer;
   rbit, sticky, sub: boolean;

   procedure bset(var a: big; v: integer);
   begin
      a.n := 1;
      a.d[0] := v
   end;

   { a := a * m + c; m and c small (a limb times m fits 31 bits) }
   procedure bmuladd(var a: big; m, c: integer);
   var
      i, x: integer;
   begin
      for i := 0 to a.n - 1 do begin
         x := a.d[i] * m + c;
         a.d[i] := x mod 65536;
         c := x div 65536
      end;
      while c > 0 do begin
         if a.n > bigmax then error(45);
         a.d[a.n] := c mod 65536;
         c := c div 65536;
         a.n := a.n + 1
      end
   end;

   procedure btrim(var a: big);
   begin
      while (a.n > 1) and (a.d[a.n - 1] = 0) do a.n := a.n - 1
   end;

   function bitlen(var a: big): integer;
   var
      b, v: integer;
   begin
      btrim(a);
      v := a.d[a.n - 1];
      b := 0;
      while v > 0 do begin
         b := b + 1;
         v := v div 2
      end;
      bitlen := (a.n - 1) * 16 + b
   end;

   { a := a * 2^k }
   procedure bshl(var a: big; k: integer);
   var
      w, i, c, x: integer;
   begin
      w := k div 16;
      k := k mod 16;
      if w > 0 then begin
         if a.n + w > bigmax then error(45);
         for i := a.n - 1 downto 0 do a.d[i + w] := a.d[i];
         for i := 0 to w - 1 do a.d[i] := 0;
         a.n := a.n + w
      end;
      c := 1;
      for i := 1 to k do c := c * 2;
      if k > 0 then bmuladd(a, c, 0)
   end;

   function bcmp(var a, b: big): integer;
   var
      i, r: integer;
   begin
      btrim(a);
      btrim(b);
      if a.n <> b.n then begin
         if a.n > b.n then bcmp := 1 else bcmp := -1
      end else begin
         r := 0;
         i := a.n - 1;
         while (r = 0) and (i >= 0) do begin
            if a.d[i] > b.d[i] then r := 1
            else if a.d[i] < b.d[i] then r := -1;
            i := i - 1
         end;
         bcmp := r
      end
   end;

   { a := a - b, b <= a }
   procedure bsub(var a, b: big);
   var
      i, x, br: integer;
   begin
      br := 0;
      for i := 0 to a.n - 1 do begin
         x := a.d[i] - br;
         if i < b.n then x := x - b.d[i];
         if x < 0 then begin
            x := x + 65536;
            br := 1
         end else
            br := 0;
         a.d[i] := x
      end;
      btrim(a)
   end;

   function bzero(var a: big): boolean;
   begin
      btrim(a);
      bzero := (a.n = 1) and (a.d[0] = 0)
   end;

   { num and den from the digits and e10 }
   procedure fraction;
   var
      i: integer;
   begin
      bset(num, 0);
      for i := first to realnd do bmuladd(num, 10, realdig[i]);
      bset(den, 1);
      if e10 >= 0 then
         for i := 1 to e10 do bmuladd(num, 10, 0)
      else
         for i := 1 to -e10 do bmuladd(den, 10, 0)
   end;

   function pow2(k: integer): integer;
   var
      i, r: integer;
   begin
      r := 1;
      for i := 1 to k do r := r * 2;
      pow2 := r
   end;

   { q := num div den, known to be below 2^54; num := the remainder }
   procedure quotient;
   var
      i: integer;
   begin
      bset(q, 0);
      for i := 1 to 3 do q.d[i] := 0;
      q.n := 4;
      for i := 53 downto 0 do begin
         t := den;
         bshl(t, i);
         if bcmp(num, t) >= 0 then begin
            bsub(num, t);
            q.d[i div 16] := q.d[i div 16] + pow2(i mod 16)
         end
      end
   end;

   { q := q div 2, or one more: ties to even, from the bit shifted
     out and the sticky remainder }
   procedure halve;
   var
      i, c: integer;
   begin
      rbit := odd(q.d[0]);
      c := 0;
      for i := 3 downto 0 do begin
         q.d[i] := q.d[i] + c * 65536;
         c := q.d[i] mod 2;
         q.d[i] := q.d[i] div 2
      end;
      if rbit and (sticky or odd(q.d[0])) then begin
         i := 0;
         q.d[0] := q.d[0] + 1;
         while q.d[i] = 65536 do begin
            q.d[i] := 0;
            i := i + 1;
            q.d[i] := q.d[i] + 1
         end
      end
   end;

begin
   first := 1;
   while (first < realnd) and (realdig[first] = 0) do
      first := first + 1;
   nd := realnd - first + 1;
   if realdig[first] = 0 then
      gcreal := newreal(0, 0, 0, ord(neg) * 32768)
   else if nd + e10 > 310 then begin
      error(45);                { too large for a real }
      gcreal := 0
   end else if nd + e10 < -325 then
      gcreal := newreal(0, 0, 0, ord(neg) * 32768)
   else begin
      fraction;
      { 2^53 <= num * 2^s / den < 2^54 }
      s := 53 - (bitlen(num) - bitlen(den));
      if s >= 0 then bshl(num, s) else bshl(den, -s);
      t := den;
      bshl(t, 53);
      if bcmp(num, t) < 0 then begin
         bshl(num, 1);
         s := s + 1
      end;
      ebits := 1076 - s;
      sub := ebits <= 0;
      if sub then begin
         { a subnormal: num * 2^1075 / den, below 2^53 }
         fraction;
         bshl(num, 1075)
      end;
      quotient;
      sticky := not bzero(num);
      halve;
      if sub then begin
         { 2^52 after rounding: the least normal }
         if q.d[3] >= 16 then ebits := 1 else ebits := 0
      end else if q.d[3] >= 32 then begin
         { 2^53 after rounding: one more bit }
         q.d[3] := 16;
         for k := 0 to 2 do q.d[k] := 0;
         ebits := ebits + 1
      end;
      if ebits >= 2047 then error(45);     { too large for a real }
      c3 := ebits * 16 + q.d[3] mod 16;
      if neg then c3 := c3 + 32768;
      gcreal := newreal(q.d[0], q.d[1], q.d[2], c3)
   end
end;

function gcrealneg(i: integer): integer;
var
   c3: integer;
begin
   c3 := reals[i].c3;
   if c3 >= 32768 then c3 := c3 - 32768 else c3 := c3 + 32768;
   gcrealneg := newreal(reals[i].c0, reals[i].c1, reals[i].c2, c3)
end;

{ the integer v as a real constant.  The digits of a real literal the
  scanner has read and the parser not yet used are kept }
function gcrealint(v: integer): integer;
var
   neg: boolean;
   k, i, savend: integer;
   tmp: array [1..12] of integer;
   save: array [1..maxidlen] of integer;
begin
   savend := realnd;
   for i := 1 to realnd do save[i] := realdig[i];
   neg := v < 0;
   v := abs(v);
   k := 0;
   repeat
      k := k + 1;
      tmp[k] := v mod 10;
      v := v div 10
   until v = 0;
   realnd := k;
   for i := 1 to k do realdig[i] := tmp[k + 1 - i];
   gcrealint := gcreal(neg, 0);
   realnd := savend;
   for i := 1 to savend do realdig[i] := save[i]
end;

{ the code of character c in the target's character set: SLOW-32 is
  ASCII, as is the host p7 is built on.  Every character constant comes
  through here; a string literal's characters through gstrlit }
function gchar(c: char): integer;
begin
   gchar := ord(c)
end;

{ The unit library, ulib (the $UNITLIB directive): each member a mark
  line, chr(28)
  and the unit's name (any case, blanks after it; a name past 8
  characters may be its first 8, as an MVS member's is), then the
  unit's text up to the next mark or the end.  pasc370 presents a
  partitioned data set this way, so this ISO code is both targets'. }
function gunitopen;
var
   buf: idname;
   k, n, i: integer;
   found, same: boolean;
begin
   found := false;
   if unitlib then begin
      reset(ulib);
      while not found and not eof(ulib) do
         if ulib^ = chr(28) then begin
            get(ulib);
            k := 0;
            while not eoln(ulib) and (k < maxidlen) do begin
               k := k + 1;
               read(ulib, buf[k])
            end;
            while (k > 0) and (buf[k] = ' ') do k := k - 1;
            readln(ulib);
            n := len;
            if (n > 8) and (k = 8) then n := 8;
            same := k = n;
            for i := 1 to n do
               if same then same := lower[buf[i]] = lower[nm[i]];
            found := same
         end else
            readln(ulib)
   end;
   gunitopen := found
end;

{ ulib at the end of the unit's text: the end, or the next mark }
function gulibend;
begin
   if eof(ulib) then gulibend := true
   else gulibend := ulib^ = chr(28)
end;

{ the host's character for the machine's code v: gchar's inverse
  (declared forward before the scanner) }
function gcharof;
begin
   gcharof := chr(v)
end;

{ the storage n bytes of data take: whole words }
function galign(n: integer): integer;
begin
   galign := (n + 3) div 4 * 4
end;

{ --------------------------------------------------- structures, sets }

{ x := y, n bytes, both addressable; frees what they held }
procedure gcopy(var x, y: item; n: integer);
begin
   gaddrto(3, x);
   gaddrto(4, y);
   loadimm(5, n);
   gcallrt('memcpy  ');
   gfree(y);
   gfree(x)
end;

{ a structured value parameter: copy what its slot points at into the
  frame }
procedure gcopyin(slot, local, n: integer);
begin
   addimm(3, 30, local);
   memop(true, 'ldw     ', 4, 30, slot);
   loadimm(5, n);
   gcallrt('memcpy  ')
end;

{ x is addressable: make it an address in a register (mind), unless it
  is a frame variable of this block, which needs none }
procedure gselectable(var x: item);
begin
   if (x.mode = mglob) or (x.mode = mtemp) or
      ((x.mode = mlocal) and (x.lev <> level)) then begin
      gaddr(x);
      x.mode := mind;
      x.adr := 0
   end
end;

{ register r := r * n }
procedure gscale(r, n: integer);
var
   k, sh: integer;
begin
   if n > 1 then begin
      k := 1;
      sh := 0;
      while k < n do begin
         k := k * 2;
         sh := sh + 1
      end;
      if k = n then emiti('slli    ', r, r, sh)
      else begin
         loadimm(1, n);
         emitr('mul     ', r, r, 1)
      end
   end
end;

{ x := the element whose offset is in i's register }
procedure gelement(var x, i: item);
begin
   if x.mode = mind then begin
      emitr('add     ', x.r, x.r, i.r);
      freereg(i.r)
   end else begin
      { x has no register; the element's address goes in i's }
      gaddrto(2, x);
      emitr('add     ', i.r, i.r, 2);
      x.mode := mind;
      x.r := i.r;
      x.adr := 0
   end
end;

{ x := x[i], an element of n bytes of an array indexed lo..hi; pk:
  bytes }
procedure gindex(var x, i: item; lo, hi, n: integer; pk: boolean);
begin
   if i.mode = mconst then begin
      if (i.val < lo) or (i.val > hi) then error(53);
      gselectable(x);
      x.adr := x.adr + (i.val - lo) * n
   end else begin
      gload(i);
      { grange takes lo off the index as it checks it }
      if rangecheck then grange(i.r, lo, hi - lo + 1, 4)
      else if lo <> 0 then addimm(i.r, i.r, -lo);
      gscale(i.r, n);
      gelement(x, i)
   end;
   x.pk := pk
end;

{ ------------------------------------------------- conformant arrays }

{ A conformant array's bounds are words in the frame of the routine it
  is a parameter of; b is such a word (mlocal), a constant, or a value
  in a register (mreg).  Into register d, 1 or 2 }
procedure gscratch(d: integer; var b: item);
var
   k: integer;
begin
   if b.mode = mconst then loadimm(d, b.val)
   else if b.mode = mreg then emitr('add     ', d, b.r, 0)
   else if b.lev = level then memop(true, 'ldw     ', d, 30, b.adr)
   else begin
      emitld('ldw     ', d, 30, offsl);
      for k := 1 to level - b.lev - 1 do
         emitld('ldw     ', d, d, offsl);
      memop(true, 'ldw     ', d, d, b.adr)
   end
end;

{ s := hi - lo, a constant when both are }
procedure gspan(var s, lo, hi: item);
var
   r: integer;
begin
   if (lo.mode = mconst) and (hi.mode = mconst) then begin
      s.mode := mconst;
      s.val := hi.val - lo.val
   end else begin
      r := getreg;
      gscratch(1, lo);
      gscratch(2, hi);
      emitr('sub     ', r, 2, 1);
      s.mode := mreg;
      s.r := r
   end;
   s.typ := tint;
   s.pk := false
end;

{ s := (hi - lo + 1) * st bytes, rounded up to words if rnd; st is a
  constant or in the register on top, which s then takes }
procedure gcsize(var s, lo, hi, st: item; rnd: boolean);
var
   r: integer;
begin
   if st.mode = mreg then r := st.r else r := getreg;
   gscratch(1, lo);
   gscratch(2, hi);
   emitr('sub     ', 2, 2, 1);
   emiti('addi    ', 2, 2, 1);
   if st.mode = mreg then emitr('mul     ', r, 2, r)
   else if st.val = 1 then emitr('add     ', r, 2, 0)
   else begin
      loadimm(1, st.val);
      emitr('mul     ', r, 2, 1)
   end;
   if rnd then begin
      emiti('addi    ', r, r, 3);
      emiti('srli    ', r, r, 2);
      emiti('slli    ', r, r, 2)
   end;
   s.mode := mreg;
   s.r := r;
   s.typ := tint;
   s.pk := false
end;

{ x := x[i] of a conformant array (or with a span, pack's first
  element): i loaded; the bounds lo and hi; i - lo must lie in 0..hi -
  lo - span, a run-time error otherwise; elements of st bytes, a
  constant or in the register on top, freed.  span (constant or in a
  register) is kept }
procedure gcindex(var x, i, lo, hi, span, st: item; pk: boolean);
var
   lab: integer;
begin
   gscratch(1, lo);
   emitr('sub     ', i.r, i.r, 1);
   gscratch(2, hi);
   emitr('sub     ', 2, 2, 1);
   if (span.mode <> mconst) or (span.val <> 0) then begin
      if span.mode = mconst then addimm(2, 2, -span.val)
      else emitr('sub     ', 2, 2, span.r);
      lab := gnewlabel;
      emitb('bge     ', 2, 0, lab);
      grterror(4);
      glabel(lab)
   end;
   lab := gnewlabel;
   emitb('bgeu    ', 2, i.r, lab);
   grterror(4);
   glabel(lab);
   if st.mode = mconst then gscale(i.r, st.val)
   else begin
      emitr('mul     ', i.r, i.r, st.r);
      freereg(st.r)
   end;
   gelement(x, i);
   x.pk := pk
end;

{ x := y, n bytes, n in the register on top (or a constant) }
procedure gcopyv(var x, y, n: item);
begin
   gaddrto(3, x);
   gaddrto(4, y);
   if n.mode = mconst then loadimm(5, n.val)
   else emitr('add     ', 5, n.r, 0);
   gcallrt('memcpy  ');
   if n.mode = mreg then freereg(n.r);
   gfree(y);
   gfree(x)
end;

{ a value conformant array: n bytes (in the register on top, freed) are
  copied from where its slot points to below the frame, and the slot
  then points at the copy }
procedure gconfin(slot: integer; var n: item);
begin
   emiti('addi    ', 1, n.r, 7);
   emiti('srli    ', 1, 1, 3);
   emiti('slli    ', 1, 1, 3);
   emitr('sub     ', 29, 29, 1);
   if stackchk then gstackcheck;
   emitr('add     ', 3, 29, 0);
   memop(true, 'ldw     ', 4, 30, slot);
   emitr('add     ', 5, n.r, 0);
   gcallrt('memcpy  ');
   memop(false, 'stw     ', 29, 30, slot);
   freereg(n.r)
end;

{ the copies made: the stack pointer, from which a label sets it, goes
  in the frame word slot }
procedure gdynbase(slot: integer);
begin
   memop(false, 'stw     ', 29, 30, slot);
   curdyn := slot
end;

{ pack and unpack: as gpack, the number of elements span + 1 }
procedure gpackv(var src, dst, span: item; ss, ds: integer);
begin
   gaddrto(3, src);
   gaddrto(4, dst);
   if span.mode = mconst then loadimm(5, span.val + 1)
   else emiti('addi    ', 5, span.r, 1);
   loadimm(6, ss);
   loadimm(7, ds);
   gcallrt('p7_pack ');
   if span.mode = mreg then freereg(span.r);
   gfree(dst);
   gfree(src)
end;

{ x := x^, x a pointer }
procedure gderefptr(var x: item);
var
   lab: integer;
begin
   gload(x);
   lab := gnewlabel;
   emitb('bne     ', x.r, 0, lab);
   grterror(6);
   glabel(lab);
   x.mode := mind;
   x.adr := 0;
   x.pk := false
end;

{ new(x), n bytes; files: there are files among them }
procedure gnew(var x: item; n: integer; files: boolean);
var
   y: item;
begin
   loadimm(3, n);
   if files then gcallrt('p7_newz ') else gcallrt('p7_new  ');
   y.mode := mreg;
   y.typ := x.typ;
   y.r := getreg;
   y.pk := false;
   emitr('add     ', y.r, 1, 0);
   gstore(x, y)
end;

procedure gdispose(var x: item; n: integer; files: boolean);
begin
   gload(x);
   emitr('add     ', 3, x.r, 0);
   loadimm(4, prevline);
   if files then begin
      loadimm(5, n);
      gcallrt('p7_dspf ')
   end else
      gcallrt('p7_disp ');
   freereg(x.r)
end;

{ the string in strbuf, as data: a static item }
procedure gstrlit(var x: item);
var
   n, i: integer;
begin
   n := gnewlabel;
   writeln(obj, '        .data');
   wglob(n);
   write(obj, ':');
   for i := 1 to strlen do begin
      if (i - 1) mod 16 = 0 then begin
         writeln(obj);
         write(obj, '        .byte ')
      end else
         write(obj, ', ');
      write(obj, gchar(strbuf[i]):1)
   end;
   { Turbo: a #0 after, so that the literal is a PChar too }
   if turbo then write(obj, ', 0');
   writeln(obj);
   writeln(obj, '        .text');
   x.mode := mglob;
   x.adr := n;
   x.r := 0;
   x.pk := false
end;

{ a constant set, as data: a static item }
procedure gconstset(var bits: setbits; var x: item);
var
   n, i, j, b, p: integer;
begin
   n := gnewlabel;
   writeln(obj, '        .data');
   writeln(obj, '        .p2align 2');
   wglob(n);
   writeln(obj, ':');
   for i := 0 to 31 do begin
      b := 0;
      p := 1;
      for j := 0 to 7 do begin
         if bits[8 * i + j] then b := b + p;
         p := p * 2
      end;
      if i mod 16 = 0 then write(obj, '        .byte ')
      else write(obj, ', ');
      write(obj, b:1);
      if i mod 16 = 15 then writeln(obj)
   end;
   writeln(obj, '        .text');
   x.mode := mglob;
   x.adr := n;
   x.r := 0;
   x.pk := false
end;

{ a set constructor's temporary, holding the constant elements so far }
procedure gsettemp(var bits: setbits; anybits: boolean; var t: item);
var
   c: item;
begin
   if anybits then gconstset(bits, c);
   gtemp(t);
   gaddrto(3, t);
   if anybits then begin
      gaddrto(4, c);
      loadimm(5, 32);
      gcallrt('memcpy  ')
   end else begin
      emitr('add     ', 4, 0, 0);
      loadimm(5, 32);
      gcallrt('memset  ')
   end
end;

{ the element e (loaded) into the set temporary t }
procedure gsetadd(var t, e: item);
begin
   gaddrto(3, t);
   emitr('add     ', 4, e.r, 0);
   loadimm(5, prevline);
   gcallrt('p7_sadd ');
   freereg(e.r)
end;

{ the elements a..b (loaded, b above a) into the set temporary t }
procedure gsetrange(var t, a, b: item);
begin
   gaddrto(3, t);
   emitr('add     ', 4, a.r, 0);
   emitr('add     ', 5, b.r, 0);
   loadimm(6, prevline);
   gcallrt('p7_srng ');
   freereg(b.r);
   freereg(a.r)
end;

{ x := x op y, sets: + - * }
procedure gsetop(op: symbol; var x, y: item);
var
   t: item;
begin
   gtemp(t);
   gaddrto(3, t);
   gaddrto(4, x);
   gaddrto(5, y);
   if op = splus then gcallrt('p7_sunn ')
   else if op = sminus then gcallrt('p7_sdif ')
   else gcallrt('p7_sint ');
   gfree(y);
   gfree(x);
   t.typ := x.typ;
   x := t
end;

{ x := x rel y, sets: = <> <= >=; a boolean in a register }
procedure gsetrel(op: symbol; var x, y: item);
begin
   if op = sgeq then begin
      gaddrto(3, y);
      gaddrto(4, x)
   end else begin
      gaddrto(3, x);
      gaddrto(4, y)
   end;
   if (op = seql) or (op = sneq) then gcallrt('p7_seq  ')
   else gcallrt('p7_sle  ');
   gfree(y);
   gfree(x);
   x.r := getreg;
   x.mode := mreg;
   x.pk := false;
   if op = sneq then emiti('xori    ', x.r, 1, 1)
   else emitr('add     ', x.r, 1, 0)
end;

{ x := x in y; x loaded, y a set above it }
procedure gin(var x, y: item);
var
   lab: integer;
begin
   gaddrto(2, y);
   emiti('sltiu   ', 1, x.r, 256);
   lab := gnewlabel;
   emitb('beq     ', 1, 0, lab);
   emiti('srli    ', 1, x.r, 5);
   emiti('slli    ', 1, 1, 2);
   emitr('add     ', 2, 2, 1);
   emitld('ldw     ', 2, 2, 0);
   emitr('srl     ', 1, 2, x.r);
   emiti('andi    ', 1, 1, 1);
   glabel(lab);
   gfree(y);
   emitr('add     ', x.r, 1, 0)
end;

{ x := x rel y, strings of n characters }
procedure gstrrel(op: symbol; var x, y: item; n: integer);
var
   o: opname;
begin
   gaddrto(3, x);
   gaddrto(4, y);
   loadimm(5, n);
   gcallrt('p7_scmp ');
   gfree(y);
   gfree(x);
   x.r := getreg;
   x.mode := mreg;
   x.pk := false;
   o := 'seq     ';
   if op = sneq then o := 'sne     '
   else if op = slss then o := 'slt     '
   else if op = sleq then o := 'sle     '
   else if op = sgtr then o := 'sgt     '
   else if op = sgeq then o := 'sge     ';
   emitr(o, x.r, 1, 0)
end;

{ write(f, x: w), x a string of n characters, w loaded above x }
{ write(f, x: w), x a char array of n: o, p7_wrs (all of it) or p7_wrz
  (up to a #0, BP 7's zero-based arrays) }
procedure gwrstr(o: opname; var x, w: item; n: integer; var f: item);
begin
   gaddrto(3, x);
   loadimm(4, n);
   emitr('add     ', 5, w.r, 0);
   gfaddr(6, f);
   gcallrt(o);
   freereg(w.r);
   gfree(x)
end;

{ short-circuit and/or: x (loaded) decides alone when it is false (and)
  or true (or); the right operand's code is jumped over.  Returns the
  label. }
function gshortbegin(op: symbol; var x: item): integer;
var
   lab, k: integer;
begin
   lab := gnewlabel;
   k := gnewlabel;
   if op = sand then emitb('bne     ', x.r, 0, k)
   else emitb('beq     ', x.r, 0, k);
   gjump(lab);
   glabel(k);
   gshortbegin := lab
end;

{ the right operand y decides: x := y; then the label }
procedure gshortend(var x, y: item; lab: integer);
begin
   gload(y);
   emitr('add     ', x.r, y.r, 0);
   freereg(y.r);
   glabel(lab)
end;

{ -------------------------------------------------------------- reals }

{ the slot of x's register, or n if it holds none }
function slotof(var x: item; n: integer): integer;
begin
   if ((x.mode = mreg) or (x.mode = mind)) and (x.r - rfirst < n) then
      slotof := x.r - rfirst
   else
      slotof := n
end;

{ everything from slot base up is free again; then the result in src (a
  pair if real, else one register) moves down to the lowest place }
procedure gsettle(base: integer; var x: item; real: boolean;
                  src: integer);
var
   p: integer;
begin
   rh := base;
   poppads;
   if real then begin
      p := getpair;
      if p <> src then begin
         emitr('add     ', p, src, 0);
         emitr('add     ', p + 1, src + 1, 0)
      end
   end else begin
      p := getreg;
      if p <> src then emitr('add     ', p, src, 0)
   end;
   x.r := p;
   x.mode := mreg;
   x.pk := false
end;

{ x as a double in a pair above everything; x an integer or a real }
function gaspair(var x: item): integer;
var
   p: integer;
begin
   if isreal(x) then begin
      if x.mode <> mreg then gload(x);
      gaspair := x.r
   end else begin
      gload(x);
      p := getpair;
      emitr('add     ', 1, x.r, 0);
      emitr('fcvt.d.w', p, 1, 0);
      gaspair := p
   end
end;

{ a run-time error when the real in pair p is an infinity or no number:
  the arithmetic does not stop by itself, so each operation that can
  overflow is followed by this }
procedure gfinite(p: integer);
var
   lab: integer;
begin
   emiti('slli    ', 1, p + 1, 1);
   loadimm(2, -2097152);          { X'FFE00000', the exponent's bits }
   lab := gnewlabel;
   emitb('bltu    ', 1, 2, lab);
   grterror(26);
   glabel(lab)
end;

{ x := x op y, reals (or an integer with a real, or / on integers) }
procedure grealop(op: symbol; var x, y: item);
var
   base, px, py, lab: integer;
   o: opname;
begin
   base := slotof(y, slotof(x, rh));
   px := gaspair(x);
   py := gaspair(y);
   if op in [splus, sminus, sstar, sslash] then begin
      o := 'fadd.d  ';
      if op = sminus then o := 'fsub.d  '
      else if op = sstar then o := 'fmul.d  '
      else if op = sslash then o := 'fdiv.d  ';
      if op = sslash then begin
         { divided by zero (ISO D.44; Turbo's run-time error 200): the
           divisor's bits but its sign all zero }
         lab := gnewlabel;
         emiti('slli    ', 1, py + 1, 1);
         emitr('or      ', 1, 1, py);
         emitb('bne     ', 1, 0, lab);
         grterror(3);
         glabel(lab)
      end;
      emitr(o, px, px, py);
      gfinite(px);
      gsettle(base, x, true, px)
   end else begin
      if op = seql then emitr('feq.d   ', 1, px, py)
      else if op = sneq then begin
         emitr('feq.d   ', 1, px, py);
         emiti('xori    ', 1, 1, 1)
      end else if op = slss then emitr('flt.d   ', 1, px, py)
      else if op = sleq then emitr('fle.d   ', 1, px, py)
      else if op = sgtr then emitr('flt.d   ', 1, py, px)
      else emitr('fle.d   ', 1, py, px);
      gsettle(base, x, false, 1)
   end
end;

{ an integer x as a real }
procedure gtoreal(var x: item);
var
   base, p: integer;
begin
   base := slotof(x, rh);
   p := gaspair(x);
   gsettle(base, x, true, p)
end;

procedure grealneg(var x: item);
begin
   gload(x);
   emitr('fneg.d  ', x.r, x.r, 0)
end;

{ abs, sqr, sqrt of a real: code 1, 2, 14 }
procedure grealfn(code: integer; var x: item);
begin
   gload(x);
   if code = 1 then emitr('fabs.d  ', x.r, x.r, 0)
   else if code = 2 then begin
      emitr('fmul.d  ', x.r, x.r, x.r);
      gfinite(x.r)
   end
   else emitr('fsqrt.d ', x.r, x.r, 0)
end;

procedure gtrunc(var x: item);
var
   base: integer;
begin
   base := slotof(x, rh);
   gload(x);
   emitr('add     ', 3, x.r, 0);
   emitr('add     ', 4, x.r + 1, 0);
   gcallrt('p7_trunc');
   gsettle(base, x, false, 1)
end;

{ a run-time routine of a double: o returns a double (r) or an integer }
procedure grealcall(o: opname; var x: item; r: boolean);
var
   base: integer;
begin
   base := slotof(x, rh);
   gload(x);
   emitr('add     ', 3, x.r, 0);
   emitr('add     ', 4, x.r + 1, 0);
   gcallrt(o);
   gsettle(base, x, r, 1);
   if o = 'exp     ' then gfinite(x.r)
end;

{ write(f, x: w: d), x a real pair, w and d loaded above it }
procedure gwrreal(var x, w, d, f: item);
begin
   emitr('add     ', 3, x.r, 0);
   emitr('add     ', 4, x.r + 1, 0);
   emitr('add     ', 5, w.r, 0);
   emitr('add     ', 6, d.r, 0);
   gfaddr(7, f);
   gcallrt('p7_wrr  ');
   freereg(d.r);
   freereg(w.r);
   freepair(x.r)
end;

{ -------------------------------------------------------------- files }

{ call o with the address of file f in r3 }
procedure gfilecall(o: opname; var f: item);
begin
   gfaddr(3, f);
   gcallrt(o)
end;

{ reset or rewrite f, elements of n bytes }
procedure gfileopen(o: opname; var f: item; n: integer; text: boolean);
begin
   gfaddr(3, f);
   loadimm(4, n);
   loadimm(5, ord(text));
   gcallrt(o)
end;

{ the reset or rewrite of f that follows opens the file named by the
  string s (an era extension); f keeps its register }
procedure gfname(var f, s: item);
begin
   gfaddr(3, f);
   gaddrto(4, s);
   loadimm(5, typs[s.typ].hi);
   gcallrt('p7_fname');
   gfree(s)
end;

{ x := o(f), an integer (a double if real); f keeps its register }
procedure gfilefn(o: opname; var f, x: item; real: boolean);
begin
   gfaddr(3, f);
   gcallrt(o);
   if real then begin
      x.r := getpair;
      emitr('add     ', x.r, 1, 0);
      emitr('add     ', x.r + 1, 2, 0)
   end else begin
      x.r := getreg;
      emitr('add     ', x.r, 1, 0)
   end;
   x.mode := mreg;
   x.pk := false
end;

{ x := f^: the buffer's address, in a register of x's own }
procedure gfbuf(var f, x: item);
begin
   gfaddr(3, f);
   gcallrt('p7_fbuf ');
   x.r := getreg;
   emitr('add     ', x.r, 1, 0);
   x.mode := mind;
   x.adr := 0;
   x.pk := false
end;

{ x := x^, x a file: its buffer, in x's own register if it has one }
procedure gfilebuf(var x: item);
var
   r: integer;
begin
   gaddrto(3, x);
   gcallrt('p7_fbuf ');
   if x.mode = mind then r := x.r else r := getreg;
   emitr('add     ', r, 1, 0);
   x.mode := mind;
   x.r := r;
   x.adr := 0;
   x.pk := false
end;

{ write routine o with the top n registers, then file f }
procedure gwrite(o: opname; n: integer; var f: item);
var
   i: integer;
begin
   for i := 0 to n - 1 do
      emitr('add     ', 3 + i, rfirst + rh - n + i, 0);
   gfaddr(3 + n, f);
   gcallrt(o);
   for i := 1 to n do freereg(rfirst + rh - 1)
end;

{ the variable of n bytes at frame offset adr, a file or with files in
  it: o (p7_finit or p7_fcls) }
procedure glocalfile(o: opname; adr, n: integer);
begin
   addimm(3, 30, adr);
   loadimm(4, n);
   gcallrt(o)
end;

{ program parameter k names the file variable at label lab }
procedure gfbind(lab, k: integer);
begin
   gla(3, lab);
   if turbo then addimm(3, 3, tprec);
   loadimm(4, k);
   gcallrt('p7_fbind')
end;

{ x := o(f), a boolean; f's register, if any, is freed first }
procedure gfilepred(o: opname; var f, x: item);
begin
   gfaddr(3, f);
   gcallrt(o);
   gfree(f);
   x.r := getreg;
   emitr('add     ', x.r, 1, 0);
   x.mode := mreg;
   x.pk := false
end;

{ ----------------------------------------- non-local goto, procedures }

{ goto label lab of the block at level tlev, whose lowest frame offset
  is low: back to its frame, its stack as at a statement, then the
  jump }
procedure gnonlocal(lab, tlev, low, dyn: integer);
var
   k: integer;
begin
   { the files of the routines left are closed while the stack still
     holds them: r3, the stack pointer there will be }
   emitld('ldw     ', 1, 30, offsl);
   for k := 1 to level - tlev - 1 do emitld('ldw     ', 1, 1, offsl);
   if tlev = 0 then
      emiti('addi    ', 3, 1, -80)
   else if dyn <> 0 then
      memop(true, 'ldw     ', 3, 1, dyn)
   else
      addimm(3, 1, -((-low + 7) div 8 * 8));
   gcallrt('p7_fgoto');
   emitld('ldw     ', 1, 30, offsl);
   for k := 1 to level - tlev - 1 do emitld('ldw     ', 1, 1, offsl);
   emitr('add     ', 30, 1, 0);
   if tlev = 0 then
      emiti('addi    ', 29, 30, -80)
   else if dyn <> 0 then
      memop(true, 'ldw     ', 29, 30, dyn)
   else
      addimm(29, 30, -((-low + 7) div 8 * 8));
   gjump(lab)
end;

{ the address of the frame slot adr of level l, into r2 }
procedure gslot(l, adr: integer);
var
   k: integer;
begin
   if l = level then
      addimm(2, 30, adr)
   else begin
      emitld('ldw     ', 2, 30, offsl);
      for k := 1 to level - l - 1 do emitld('ldw     ', 2, 2, offsl);
      addimm(2, 2, adr)
   end
end;

{ call the procedural parameter in slot adr of level l: its code address
  and static link are the slot's two words }
procedure gcallformal(l, adr, save, mark: integer);
var
   n: integer;
begin
   n := rh + argmem;
   gslot(l, adr);
   emitld('ldw     ', 1, 2, 0);
   emitld('ldw     ', 2, 2, 4);
   gargs;
   emiti('jalr    ', 31, 1, 0);
   gaftercall(n, save, mark)
end;

{ ------------------------------------- Turbo's pointers and routines }

{ x := the code address of routine s (outermost: no static link) }
procedure gprocaddr(s: integer; var x: item);
begin
   x.r := getreg;
   wop('lui     ');
   write(obj, ' r', x.r:1, ', %hi(');
   wproc(s);
   writeln(obj, ')');
   wop('addi    ');
   write(obj, ' r', x.r:1, ', r', x.r:1, ', %lo(');
   wproc(s);
   writeln(obj, ')');
   pc := pc + 8;
   x.mode := mreg;
   x.pk := false
end;

{ a procedural variable's value v, kept in a temporary t before a call
  through it keeps its registers }
procedure gprocsave(var v, t: item);
begin
   gload(v);
   gtempn(t, 4);
   emitst('stw     ', 29, depth - t.adr, v.r);
   freereg(v.r)
end;

{ a call through the code address kept in temporary t, its argument
  words in r11 up }
procedure gcallind(var t: item; save, mark: integer);
var
   n: integer;
begin
   n := rh + argmem;
   memop(true, 'ldw     ', 1, 29, depth - t.adr);
   emitr('add     ', 2, 30, 0);
   gargs;
   emiti('jalr    ', 31, 1, 0);
   gaftercall(n, save, mark)
end;

{ ----------------------------------------------- Turbo's asm blocks }

{ An asm block's lines are SLOW-32 assembly, written through as they
  are, the front end handing over its text a character at a time and
  its Pascal names as references, which are made here: a variable's
  place (r30+off for the routine's own, its label for a static one), a
  routine's label, a number, a block's own label (@name). }

{ a block begins: its number }
function gasmbegin: integer;
begin
   asmblocks := asmblocks + 1;
   asmbol := true;
   writeln(obj, '# asm');
   gasmbegin := asmblocks
end;

procedure gasmstart;
begin
   if asmbol then begin
      write(obj, '        ');
      asmbol := false
   end
end;

{ a blank between an instruction's words }
procedure gasmspace;
begin
   if not asmbol then write(obj, ' ')
end;

procedure gasmchar(c: char);
begin
   gasmstart;
   write(obj, c)
end;

{ the end of an instruction: counted as two, for branch distances }
procedure gasmeol;
begin
   if not asmbol then begin
      writeln(obj);
      pc := pc + 8;
      asmbol := true
   end
end;

{ a variable's place: lev 0 a static one at label adr, else the
  routine's own frame, plus off }
procedure gasmmem(lev, adr, off: integer);
begin
   gasmstart;
   if lev = 0 then begin
      wglob(adr);
      if off > 0 then write(obj, '+', off:1)
      else if off < 0 then write(obj, off:1)
   end else
      write(obj, 'r30+', adr + off:1)
end;

procedure gasmproc(s: integer);
begin
   gasmstart;
   wproc(s)
end;

procedure gasmnum(v: integer);
begin
   gasmstart;
   write(obj, v:1)
end;

{ block b's own label @name, the name in idbuf }
procedure gasmlabel(b: integer);
var
   k: integer;
begin
   gasmstart;
   write(obj, '.La', b:1, '_');
   for k := 1 to idlen do write(obj, idbuf[k])
end;

procedure gasmend;
begin
   gasmeol;
   writeln(obj, '# end asm')
end;

{ ---------------------------------------------------- Turbo's objects }

{ object type t's virtual-method table: its label }
procedure wvmt(t: integer);
begin
   if typs[t].vmtsym <> 0 then wextname(typs[t].vmtsym)
   else wglob(typs[t].vmtlab)
end;

{ a typed constant's pointer to object type t's table (a TStreamRec's
  VmtLink) }
procedure gdatavmt(t: integer);
begin
   if not quietdata then begin
      write(obj, '        .word ');
      wvmt(t);
      writeln(obj)
   end
end;

{ object type t's virtual-method table, as data: its instances' size and
  the size negated (as TP's has them), then each virtual method's code
  address, slot 1 at 8; meth[k] slot k's routine }
procedure gvmtbegin(t: integer);
begin
   if not quietdata then begin
      writeln(obj, '        .data');
      writeln(obj, '        .p2align 2');
      if typs[t].vmtsym <> 0 then begin
         write(obj, '        .globl ');
         wvmt(t);
         writeln(obj)
      end;
      wvmt(t);
      writeln(obj, ':');
      writeln(obj, '        .word ', typs[t].size:1);
      writeln(obj, '        .word ', -typs[t].size:1)
   end
end;

procedure gvmtslot(s: integer);
begin
   if not quietdata then begin
      write(obj, '        .word ');
      wproc(s);
      writeln(obj)
   end
end;

procedure gvmtend;
begin
   if not quietdata then writeln(obj, '        .text')
end;

{ a method call's Self: the instance's address loaded from temporary
  ts into the next argument register }
procedure gselfarg(var ts: item);
var
   r: integer;
begin
   r := getreg;
   emitld('ldw     ', r, 29, depth - ts.adr)
end;

{ vt := the code address in slot k of the table whose link is at off in
  the instance whose address temporary ts holds (a virtual call) }
procedure gvirt(var ts, vt: item; off, k: integer);
var
   r: integer;
begin
   r := getreg;
   emitld('ldw     ', r, 29, depth - ts.adr);
   memop(true, 'ldw     ', r, r, off);
   memop(true, 'ldw     ', r, r, 8 + 4 * (k - 1));
   gtempn(vt, 4);
   emitst('stw     ', 29, depth - vt.adr, r);
   freereg(r)
end;

{ the instance whose address temporary ts holds is a t: its link set to
  t's table, as a constructor's caller does }
procedure gsetvmt(var ts: item; off, t: integer);
var
   r, v: integer;
begin
   r := getreg;
   v := getreg;
   emitld('ldw     ', r, 29, depth - ts.adr);
   wop('lui     ');
   write(obj, ' r', v:1, ', %hi(');
   wvmt(t);
   writeln(obj, ')');
   wop('addi    ');
   write(obj, ' r', v:1, ', r', v:1, ', %lo(');
   wvmt(t);
   writeln(obj, ')');
   pc := pc + 8;
   memop(false, 'stw     ', v, r, off);
   freereg(v);
   freereg(r)
end;

{ with $R+, a virtual call's check that a constructor has set the link
  at off in the instance whose address temporary ts holds }
procedure gvirtcheck(var ts: item; off: integer);
begin
   if rangecheck then begin
      emitld('ldw     ', 3, 29, depth - ts.adr);
      memop(true, 'ldw     ', 3, 3, off);
      loadimm(4, prevline);
      gcallrt('p7_vchk ')
   end
end;

{ the link at adr in this routine's frame set to object type t's table }
procedure gvmtlocal(adr, t: integer);
begin
   wop('lui     ');
   write(obj, ' r3, %hi(');
   wvmt(t);
   writeln(obj, ')');
   wop('addi    ');
   write(obj, ' r3, r3, %lo(');
   wvmt(t);
   writeln(obj, ')');
   pc := pc + 8;
   memop(false, 'stw     ', 3, 30, adr)
end;

{ x := TypeOf: t's table's address (byvar false), or the link at off in
  instance x }
procedure gtypeof(var x: item; t, off: integer; byvar: boolean);
begin
   if byvar then begin
      gaddr(x);
      memop(true, 'ldw     ', x.r, x.r, off)
   end else begin
      x.r := getreg;
      wop('lui     ');
      write(obj, ' r', x.r:1, ', %hi(');
      wvmt(t);
      writeln(obj, ')');
      wop('addi    ');
      write(obj, ' r', x.r:1, ', r', x.r:1, ', %lo(');
      wvmt(t);
      writeln(obj, ')');
      pc := pc + 8
   end;
   x.mode := mreg;
   x.pk := false
end;

{ x := y, objects of n bytes: all but x's link to its table at off,
  which TP's assignment leaves as it was }
procedure gobjcopy(var x, y: item; n, off: integer);
begin
   gaddrto(3, x);
   gaddrto(4, y);
   loadimm(5, n);
   loadimm(6, off);
   gcallrt('p7_ocopy');
   gfree(y);
   gfree(x)
end;

{ x := the word temporary ts holds, in a register }
{ a Turbo constructor's result, v (1: built, 0: Fail), in the result
  slot it returns from }
procedure gsetresult(v: integer);
begin
   loadimm(1, v);
   memop(false, 'stw     ', 1, 30, offres)
end;

{ a variable cast of x (its own type still) to t: on SLOW-32, little-
  endian, a narrower ordinal's bytes are already at x's address; a big-
  endian target moves to the low-order end here }
procedure gvarcast(var x: item; t: integer);
begin
end;

procedure gtempload(var ts, x: item);
begin
   x.r := getreg;
   emitld('ldw     ', x.r, 29, depth - ts.adr);
   x.mode := mreg;
   x.pk := false
end;

{ x := a new block of n bytes, its address in a register }
procedure gnewptr(var x: item; n: integer; files: boolean);
begin
   loadimm(3, n);
   if files then gcallrt('p7_newz ') else gcallrt('p7_new  ');
   x.r := getreg;
   emitr('add     ', x.r, 1, 0);
   x.mode := mreg;
   x.pk := false
end;

{ Dispose of the block whose address temporary ts holds }
procedure gdisptemp(var ts: item);
begin
   emitld('ldw     ', 3, 29, depth - ts.adr);
   loadimm(4, prevline);
   gcallrt('p7_disp ')
end;

{ after new(p, Init): the constructor's boolean b; if it failed, the
  object in temporary ts is disposed of and the temporary made nil;
  lab is where a caller's own nil store goes past (glabel it) }
procedure gnewfail(var b, ts: item; var lab: integer);
begin
   lab := gnewlabel;
   gload(b);
   emitb('bne     ', b.r, 0, lab);
   freereg(b.r);
   gdisptemp(ts);
   emitst('stw     ', 29, depth - ts.adr, 0)
end;

{ Move(src, dst, n) and FillChar(x, n, v): addresses in registers,
  n and v loaded }
procedure gmove(var s, d, n: item);
begin
   emitr('add     ', 3, d.r, 0);
   emitr('add     ', 4, s.r, 0);
   emitr('add     ', 5, n.r, 0);
   gcallrt('memmove ');
   freereg(n.r);
   freereg(d.r);
   freereg(s.r)
end;

procedure gfill(var x, n, v: item);
begin
   emitr('add     ', 3, x.r, 0);
   emitr('add     ', 4, v.r, 0);
   emitr('add     ', 5, n.r, 0);
   gcallrt('memset  ');
   freereg(v.r);
   freereg(n.r);
   freereg(x.r)
end;

{ o(x), x the address of a pointer variable in a register, n loaded or
  0: GetMem, FreeMem, Mark, Release }
procedure gheap(o: opname; var x, n: item);
begin
   emitr('add     ', 3, x.r, 0);
   if n.mode = mreg then emitr('add     ', 4, n.r, 0)
   else loadimm(4, 0);
   gcallrt(o);
   if n.mode = mreg then freereg(n.r);
   freereg(x.r)
end;

{ x := MemAvail or MaxAvail }
procedure gmemavail(var x: item);
begin
   gcallrt('p7_mavl ');
   x.r := getreg;
   emitr('add     ', x.r, 1, 0);
   x.mode := mreg;
   x.pk := false
end;


{ procedure s as an argument: two words, its code address and static
  link }
procedure gprocarg(s: integer);
var
   t, u, k, body: integer;
begin
   t := getreg;
   u := getreg;
   if syms[s].isformal then begin
      gslot(syms[s].lev, syms[s].adr);
      emitld('ldw     ', t, 2, 0);
      emitld('ldw     ', u, 2, 4)
   end else begin
      wop('lui     ');
      write(obj, ' r', t:1, ', %hi(');
      wproc(s);
      writeln(obj, ')');
      wop('addi    ');
      write(obj, ' r', t:1, ', r', t:1, ', %lo(');
      wproc(s);
      writeln(obj, ')');
      pc := pc + 8;
      body := syms[s].lev + 1;
      if level = body - 1 then
         emitr('add     ', u, 30, 0)
      else begin
         emitld('ldw     ', u, 30, offsl);
         for k := 1 to level - body do emitld('ldw     ', u, u, offsl)
      end
   end
end;

{ pack and unpack: n elements from src to dst, of ss and ds bytes; both
  addressable items, dst above src }
procedure gpack(var src, dst: item; n, ss, ds: integer);
begin
   gaddrto(3, src);
   gaddrto(4, dst);
   loadimm(5, n);
   loadimm(6, ss);
   loadimm(7, ds);
   gcallrt('p7_pack ');
   gfree(dst);
   gfree(src)
end;

{ the set y (addressable) has no element outside lo..hi }
procedure gsetcheck(var y: item; lo, hi: integer);
begin
   if rangecheck then begin
      gaddrto(3, y);
      loadimm(4, lo);
      loadimm(5, hi);
      loadimm(6, prevline);
      gcallrt('p7_schk ')
   end
end;

{ Turbo: the set y (addressable) with no element outside lo..hi, a
  temporary if it was not one }
procedure gsetmask(var y: item; lo, hi: integer);
var
   t: item;
begin
   if y.mode <> mtemp then begin
      gtemp(t);
      t.typ := y.typ;
      gcopy(t, y, 32);
      y := t
   end;
   gaddrto(3, y);
   loadimm(4, lo);
   loadimm(5, hi);
   gcallrt('p7_smsk ')
end;

{ a with statement's record x (made selectable): an address in a
  register goes into a stack slot, where spills cannot take it -- a call
  made inside the with statement reuses the registers for its
  arguments }
procedure gwith(var x: item);
begin
   if x.mode = mind then begin
      addimm(29, 29, -4);
      depth := depth + 4;
      emitst('stw     ', 29, 0, x.r);
      freereg(x.r);
      x.mode := mstk;
      x.lev := depth;
      x.r := 0
   end
end;

{ a field of with record w, at offset off, as x }
procedure gwithfield(var w, x: item; off: integer);
begin
   x := w;
   if w.mode = mstk then begin
      x.r := getreg;
      memop(true, 'ldw     ', x.r, 29, depth - w.lev);
      x.mode := mind
   end;
   x.adr := w.adr + off
end;

{ a statement's label: the stack pointer is set from the frame, so a
  goto arriving from anywhere -- out of a with statement, out of a
  routine -- finds the stack as this statement does }
procedure glabelstmt(lab: integer);
begin
   glabel(lab);
   if curdyn = 0 then
      addimm(29, 30, -(curframe + depth))
   else begin
      memop(true, 'ldw     ', 29, 30, curdyn);
      addimm(29, 29, -depth)
   end
end;
