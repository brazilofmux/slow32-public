program cfvalwhole(output);
var x: array [1..3] of integer;
procedure q(a: array [lo..hi: integer] of integer);
begin end;
procedure p(var a: array [lo..hi: integer] of integer);
begin q(a) end;
begin p(x) end.
