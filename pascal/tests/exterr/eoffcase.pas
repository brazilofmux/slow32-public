program eoffcase(output);
{ otherwise needs $E+ }
var i: integer;
begin
   i := 1;
   case i of
      1: writeln('one')
      otherwise writeln('other')
   end
end.
