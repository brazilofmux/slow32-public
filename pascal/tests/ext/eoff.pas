{$E-}
program eoff(output);
{ without $E+, otherwise, external, fortran and segment are ordinary
  identifiers, as ISO 7185 has them }
const otherwise = 3;
var segment, i: integer;
procedure external(fortran: integer);
begin
   writeln('external ', fortran:1)
end;
begin
   segment := 0;
   for i := 2 to 4 do
      case i of
         2: segment := segment + 1;
         otherwise: segment := segment + 10;
         4: external(segment)
      end
end.
