program tpgoto;
{ Turbo Pascal has no goto out of a routine }
label 9;
procedure p;
begin
   goto 9
end;
begin
   p;
9:
end.
