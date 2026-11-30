program tplabels;
{ Turbo's labels may be identifiers; a for statement's control may be a
  global, and may be assigned in its loop (TP stops when it equals the
  limit); a function's result need not be assigned on every path }
label Schluss, again, 10;
var i, gi: integer;
function f(n: integer): integer;
begin
  if n > 100 then f := 1
end;
procedure p;
var k: integer;
begin
  for gi := 1 to 3 do write(gi);
  for k := 3 downto 1 do begin
    write(k);
    if k = 2 then k := 1
  end;
  writeln
end;
begin
  i := 0;
again:
  i := i + 1;
  if i < 3 then goto again;
  if i = 3 then goto Schluss;
  writeln('not reached');
Schluss:
  writeln(i);
  p;
  for i := 1 to 10 do begin write(i); if i = 4 then i := 9 end;
  writeln;
  goto 10;
  writeln('skipped');
10:
  if f(200) = 1 then writeln('f')
end.
