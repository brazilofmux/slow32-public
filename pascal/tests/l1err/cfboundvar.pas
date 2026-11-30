program cfboundvar(output);
var x: array [1..3] of integer;
procedure r(var i: integer);
begin end;
procedure p(var a: array [lo..hi: integer] of integer);
begin r(hi) end;
begin p(x) end.
