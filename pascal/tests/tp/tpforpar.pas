program tpforpar;
{ TP 5.5 takes a value parameter as a for statement's control
  variable (ISO does not; tperr/tpforvar has the var one TP refuses) }
procedure p(n: integer);
begin
  for n := 1 to 3 do write(n);
  writeln(' ', n)
end;
begin
  p(0)
end.
