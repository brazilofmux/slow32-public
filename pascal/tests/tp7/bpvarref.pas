program bpvarref;
{ BP 7's variable references: f(x)^ and Pointer(@x)^ as variables, an
  untyped const parameter, an unused label }
type pa = ^ta; ta = array [1..4] of integer;
var a: ta; b: array [1..4] of integer; i: integer; p: pointer;
function loc(n: integer): pa;
begin
  if n = 1 then loc := @a else loc := @b
end;
procedure show(const x);
type t4 = array [1..4] of integer;
begin
  write(t4(x)[1], t4(x)[4], ' ')
end;
label unused;
begin
  for i := 1 to 4 do a[i] := i;
  move(loc(1)^, loc(2)^, sizeof(a));
  writeln(b[1], b[4]);
  p := @a;
  fillchar(pa(p)^, sizeof(ta), 0);
  writeln(a[2]);
  move(pointer(@b)^, a, 8);
  show(a); show(b); writeln
end.
