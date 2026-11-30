program confidx(output);
{ hand-checked: an index outside a conformant array's bounds }
var v: array [3..6] of integer; i: integer;
procedure p(var a: array [lo..hi: integer] of integer; k: integer);
begin
   a[k] := k;
   writeln('set ', k:1)
end;
begin
   for i := 3 to 7 do p(v, i)
end.
