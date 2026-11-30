program tpval;
{ val's code is written as wide as its variable: an integer code in
  a record (packed to the byte) once took the next field's two bytes
  with it; found by pasc370 }
type r = record code: integer; guard: integer; n: byte; tail: byte end;
var x: r; w: word; l: longint; f: real;
begin
   x.guard := 1234;
   x.tail := 77;
   val('12x', x.guard, x.code);
   writeln(x.code, ' ', x.guard);
   x.guard := 1234;
   val('5', x.n, x.code);
   writeln(x.code, ' ', x.guard, ' ', x.n, ' ', x.tail);
   val('70000', l, x.code);
   writeln(l, ' ', x.code, ' ', x.guard);
   val('2.5e1', f, x.code);
   writeln(f:0:1, ' ', x.code, ' ', x.guard);
   val('$FFFF', w, x.code);
   writeln(w, ' ', x.code, ' ', x.guard, ' ', x.tail)
end.
