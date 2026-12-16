program caseline(output);
{ hand-checked: a value with no constant is told at the case, not at
  its last constant (FPC goes on) }
var
   n: integer;
begin
   n := 4;
   case n of
      1: writeln('one');
      2:
         writeln('two')
   end
end.
