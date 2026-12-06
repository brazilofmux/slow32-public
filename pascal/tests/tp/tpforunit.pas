program tpforunit;
{ a for over a unit variable stores through the unit's name, and a
  byte control is stored as a byte }
uses forunit;
var b: byte; g: integer;
begin
   bump;
   writeln;
   writeln(n);
   g := 12345;
   for b := 1 to 3 do write(b);
   writeln(' ', g, ' ', b);
   for filemode := 0 to 2 do write(filemode);
   writeln(' ', filemode)
end.
