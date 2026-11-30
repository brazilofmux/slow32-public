program cffixed(output);
type t = array [1..3] of integer;
var x: t;
procedure q(var b: t);
begin end;
procedure p(var a: array [lo..hi: integer] of integer);
begin q(a) end;
begin p(x) end.
