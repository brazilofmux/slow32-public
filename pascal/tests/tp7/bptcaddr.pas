{$F+}
program bptcaddr;
{ BP 7's typed constants holding addresses: @v in a record and an
  array, a procedure in a procedural constant }
type bt = record c: byte; d: ^integer end;
     pr = procedure;
var x1, x2: integer;
procedure hi; begin writeln('hi') end;
const block1: bt = (c: 3; d: @x1);
      tab: array [1..2] of ^integer = (@x1, @x2);
      act: pr = hi;
begin
  x1 := 11; x2 := 22;
  writeln(block1.c, ' ', block1.d^, ' ', tab[2]^, ' ', tab[1]^);
  act
end.
