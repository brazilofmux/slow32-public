program tpdiv;
{ division by zero is Turbo's run-time error 200 }
var i, j: integer;
begin
   j := 0;
   writeln('before');
   i := 5 div j;
   writeln(i)
end.
