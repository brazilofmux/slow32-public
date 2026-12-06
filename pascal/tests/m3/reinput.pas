program reinput(input, output);
{ hand-checked: reset(input) reads the program's input again from
  its start.  FPC's reset leaves the next character a blank }
var c: char;
begin
   read(c);
   writeln(c);
   reset(input);
   read(c);
   writeln(c)
end.
