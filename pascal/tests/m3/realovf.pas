program realovf(output);
{ hand-checked: a real too large is an error, and no infinity }
var x: real;
begin
   x := 1.0e300;
   writeln(x * 1.0e8, x / 1.0e-8);
   x := x * x
end.
