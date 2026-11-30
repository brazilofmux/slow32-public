program confbnd(output);
{ hand-checked: a conformant array passed on to a schema whose index
  type does not hold its bounds -- found when the call is made }
type small = 1..10;
var v: array [1..5] of integer; w: array [0..5] of integer;
procedure inner(var a: array [lo..hi: small] of integer);
begin
   writeln('inner ', lo:1, ' ', hi:1)
end;
procedure outer(var a: array [lo..hi: integer] of integer);
begin
   inner(a)
end;
begin
   outer(v);
   outer(w)
end.
