program tpasm;
{ hand-checked: asm blocks of SLOW-32 assembly, with Pascal's names in
  them (no TP oracle: TP's asm is x86); answers worked out below.
  longint throughout: ldw and stw move 4 bytes, and Turbo's integer
  is 2 (ldh, sth) }
type pair = record lo, hi: longint end;
const ten = 10; mask = $0F;
var g: longint; gp: pair; i, r: longint;
function twice(x: longint): longint;
begin
   twice := x * 2
end;
{ an assembler function: its result left in r1 }
function add3(a, b, c: longint): longint; assembler;
asm
   ldw r1, a          # a, b, c: the frame's parameter slots
   ldw r2, b
   add r1, r1, r2
   ldw r2, c
   add r1, r1, r2
end;
{ an assembler procedure with a var parameter: its slot holds the
  address }
procedure bump(var v: longint; by: longint); assembler;
asm
   ldw r1, v; ldw r2, r1+0      { r1 := @v, r2 := v }
   ldw r3, by
   add r2, r2, r3
   stw r1+0, r2
end;
{ asm inside an ordinary function: a loop, a local label, its result }
function sumto(n: longint): longint;
var s, k: longint;
begin
   s := 0;
   asm
      addi r1, r0, 1      (* k from 1 *)
      add r2, r0, r0
      ldw r3, n
   @loop:
      add r2, r2, r1
      addi r1, r1, 1
      bge r3, r1, @loop
      stw s, r2
      stw k, r1
   end;
   sumto := s + k * 0;
   asm
      ldw r1, sumto
      addi r1, r1, ten
      stw sumto, r1
   end
end;
begin
   g := 5;
   asm
      lui r1, %hi(g)
      ldw r2, r1+%lo(g)
      addi r2, r2, mask       # 5 + 15
      stw r1+%lo(g), r2
   end;
   writeln(g);                                    { 20 }
   writeln(add3(1, 20, 300));                     { 321 }
   i := 7;
   bump(i, 5);
   writeln(i);                                    { 12 }
   writeln(sumto(10));                            { 55 + 10 = 65 }
   gp.lo := 3;
   gp.hi := 4;
   asm
      lui r1, %hi(gp.hi)
      ldw r2, r1+%lo(gp.hi)
      addi r3, r0, pair.hi    # 4: hi's offset
      mul r2, r2, r3
      stw r1+%lo(gp.lo), r2
   end;
   writeln(gp.lo, ' ', gp.hi);                    { 16 4 }
   asm
      addi r3, r0, 21
      jal r31, twice          # r3 the argument, r1 the result
      lui r2, %hi(r)
      stw r2+%lo(r), r1
   end;
   writeln(r)                                     { 42 }
end.
