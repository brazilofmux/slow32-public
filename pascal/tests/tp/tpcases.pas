program tpcases;
{ hand-checked: TP 5.5 and BP 7 refuse a case constant past 16 bits
  (error 112), which p7 takes.  Ranges on longint: a span that does
  not fit in a signed difference, a low bound of -2147483648
  ($80000000), and 0 }
var i, n: longint;
begin
   i := $80000000;
   case i of
      $80000000..$80000001: n := 1;
      -2000000000..2000000000: n := 2;
      2000000001..2000000010: n := 3
   else n := 4
   end;
   writeln(n);
   i := 5;
   case i of
      -2000000000..2000000000: n := 5;
      2000000001..2000000002: n := 6
   else n := 7
   end;
   writeln(n);
   i := 2000000005;
   case i of
      1..10: n := 8;
      2000000000..2000000010: n := 9
   else n := 10
   end;
   writeln(n);
   i := 0;
   case i of
      0: n := 11;
      1: n := 12
   else n := 13
   end;
   writeln(n)
end.
