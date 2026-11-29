program divzero(output);
{ hand-checked: div by zero is an error (ISO 6.7.2.2); exit status 2 }
var i, j: integer;
begin
   j := 3;
   for i := 2 downto 0 do writeln(j div i:1)
end.
