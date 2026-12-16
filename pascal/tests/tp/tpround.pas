program tpround;
{ round of constants and of variables }
const
   a = round(2.5); b = round(-2.5); c = round(2147483646.5);
   d = round(0.4999); e = trunc(2147483647.0); f = round(-3.49);
var
   x: real;
begin
   writeln(a, ' ', b, ' ', c, ' ', d, ' ', e, ' ', f);
   x := 0.5;
   writeln(round(x), ' ', round(-x));
   writeln(round(x * 3), ' ', round(x - 1))
end.
