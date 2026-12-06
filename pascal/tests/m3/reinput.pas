program reinput(input, output);
{ hand-checked: reset(input) is implementation-defined (6.10).  p7
  takes nothing back, as it cannot from a pipe, so a file answers as
  a pipe would.  FPC's reset leaves the next character a blank }
var c: char;
begin
   read(c);
   writeln(c);
   reset(input);
   read(c);
   writeln(c)
end.
