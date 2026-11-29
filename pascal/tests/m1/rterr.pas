program rterr(output);
{ hand-checked: a case with no matching constant is an error (ISO 6.8.3.5);
  p7 stops with exit status 2 }
var i: integer;
begin
   for i := 1 to 3 do
      case i of
         1, 2: writeln(i:1)
      end;
   writeln('not reached')
end.
