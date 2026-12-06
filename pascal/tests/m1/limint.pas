program limint(output);
{ -2147483648 is a representable integer.  It is not a constant here:
  -maxint - 1 overflows while folding }
var i: integer; r: real;
begin
   i := -maxint;
   r := i;
   r := r - 1.0;
   writeln(round(r):1);
   writeln(trunc(r):1);
   r := r - 0.9;
   writeln(trunc(r):1)
end.
