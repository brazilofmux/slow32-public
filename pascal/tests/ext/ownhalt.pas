(*$E+*)
program ownhalt(output);
{ a program's own halt is the one called, under $E+ too;
  hand-checked }
procedure halt(n: integer);
begin
   writeln('mine ', n:1)
end;
begin
   halt(3);
   writeln('after')
end.
