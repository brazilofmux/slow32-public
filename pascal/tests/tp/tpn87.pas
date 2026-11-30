{$N+}
program tpn87;
{ $N+: reals written as the 8087 writes them -- 15 digits in a field
  of 23, w - 9 in a field of w, at most 18, four-digit exponents; the
  same rounding in fixed form.  Values worked in double: their digits
  are the same in an extended }
var d: double; e: extended;
begin
  d := 1/3; e := 2/3;
  writeln(d); writeln(e); writeln(-d);
  writeln(d:10); writeln(d:8); writeln(d:40);
  writeln(d:0:3, ' ', d:0:15, ' ', d:0:20, ' ',
          123456.789:0:2);
  writeln(0.0); writeln(1e-5); writeln(-12345.678e10)
end.
