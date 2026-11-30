program tpblkgot;
{ blockread's count is written as wide as its variable: a word
  count in a record (packed to the byte) once took the next field's
  two bytes with it; found by pasc370 }
type r = record got: word; guard: integer end;
var u: file; buf: array [1..8] of byte; x: r; i: integer;
begin
  for i := 1 to 8 do buf[i] := i;
  assign(u, 'BG.DAT'); rewrite(u, 1);
  blockwrite(u, buf, 8); close(u);
  reset(u, 1); x.guard := 1234;
  blockread(u, buf, 5, x.got); writeln(x.got, ' ', x.guard);
  blockread(u, buf, 5, x.got);
  writeln(x.got, ' ', x.guard, ' ', buf[1]);
  close(u)
end.
