program tprovf;
{ Turbo's run-time error 205: a real too large }
var x: real;
begin
   x := 700;
   writeln(exp(80) > 1);
   x := exp(x * x)
end.
