program tpsucc;
{ succ and pred of narrow variables, loaded at their own width: a
  byte at the end of a heap block was read as four bytes (memcheck
  says so; the answer was right on little-endian SLOW-32 and wrong on
  S/370) }
type rec = record n: integer; b: byte; s: shortint; w: word end;
var p: ^rec; r: rec;
begin
   new(p);
   p^.n := 1; p^.b := 255; p^.s := -128; p^.w := 0;
   writeln(succ(p^.b), ' ', pred(p^.b), ' ', pred(p^.s), ' ',
           succ(p^.s), ' ', pred(p^.w), ' ', succ(p^.w));
   r.b := 0; r.s := 127; r.w := 65535;
   writeln(pred(r.b), ' ', succ(r.s), ' ', succ(r.w))
end.
