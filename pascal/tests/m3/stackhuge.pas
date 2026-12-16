program stackhuge(output);
{ hand-checked: a routine whose variables are larger than all of the
  storage below the stack: the subtraction passes 0, and is still seen }
type
   big = array [1..4000000] of integer;
procedure p;
var
   a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, q, r, s, t: big;
begin
   a[1] := 1;
   t[4000000] := 1
end;
begin
   writeln('before');
   p;
   writeln('after')
end.
