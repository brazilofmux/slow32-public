program tpfoldk;
{ constant expressions: integers wrap at 32 bits, reals in full }
const
   least = -maxlongint - 1;
   over = maxlongint + 1;
   prod = 46341 * 46341;
   big = 65536 * 65536 + 7;
   same = -least;
   quot = $80000000 div -1;
   r = 1.1 * 2.5;
   third = 1.0 / 3.0;
   t = trunc(-2.5);
   u = round(2.5);
   a = abs(-1.5);
begin
   writeln(least, ' ', over, ' ', prod, ' ', big, ' ', same, ' ', quot);
   writeln(abs(least), ' ', $80000000 mod -1);
   writeln(r:12:9, third:12:9, ' ', t, ' ', u, a:5:1)
end.
