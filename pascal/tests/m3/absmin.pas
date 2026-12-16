program absmin(output);
{ hand-checked: the integer whose abs does not fit is an error, told at
  its own line, not the next one's }
var i: integer;
begin
   i := -maxint;
   writeln(abs(i), -i);
   i := i - 1;
   i := abs(i)
end.
