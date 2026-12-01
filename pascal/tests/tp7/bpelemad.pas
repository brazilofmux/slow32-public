program bpelemad;
{ BP 7's typed constants holding an element's address: @a[i], @m[i, j] }
type bt = record c: byte; d: ^integer end;
var a2: array [1..5] of integer; m: array [0..2, 0..3] of integer;
const b7: bt = (c: 4; d: @a2[2]);
      pm: ^integer = @m[1, 2];
var i, j: integer;
begin
  for i := 1 to 5 do a2[i] := i * 10;
  for i := 0 to 2 do for j := 0 to 3 do m[i, j] := i * 10 + j;
  writeln(b7.c, ' ', b7.d^, ' ', pm^)
end.
