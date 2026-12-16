program roundhalf(output);
{ hand-checked: FPC rounds a half to even.  The number just below a half
  is nearer 0 than 1, though adding a half to it gives 1 }
var
   x: real;
begin
   x := 0.49999999999999994;
   writeln(round(x):2, round(-x):2, round(0.5):2, round(-0.5):3);
   x := 2147483647.4;
   writeln(round(x), round(-x - 1):12, round(1.5):2, round(2.5):2)
end.
