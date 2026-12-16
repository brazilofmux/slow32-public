program stackbig(output);
{ hand-checked: one frame, or one copy of an array, larger than the
  stack }
type
   big = array [1..4000000] of integer;
var
   x: big;
procedure copied(a: array [l..h: integer] of integer; n: integer);
begin
   if n > 0 then begin
      writeln(n:1);
      copied(x, n - 1)
   end
end;
begin
   x[1] := 1;
   copied(x, 2);
   copied(x, 20)
end.
