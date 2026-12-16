program rtline(output);
{ hand-checked: an error at a line's end is told at that line }
var
   i: 1..5;
   n: integer;
begin
   n := 9;
   i := n;

   writeln(i)
end.
