program tpsqrt;
{ sqrt of a negative number is Turbo's run-time error 207 }
var r: real;
begin
   r := -1.0;
   writeln(sqrt(-r):0:3);
   writeln(sqrt(r))
end.
