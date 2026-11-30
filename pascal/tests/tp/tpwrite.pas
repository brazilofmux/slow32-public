program tpwrite;
{ Turbo Pascal's write: integers and booleans as wide as they need,
  TRUE and FALSE, a string wider than its field written whole, reals
  in TP's E form (w - 7 digits, 1 to 10) and fixed form (at most 11
  significant digits).  Decimal ties are left out: TP's 6-byte real
  and a double part there (docs/plans/turbo.md). }
var i: integer; r: real; b: boolean;
begin
   i := -42; b := false; r := 1234.5678;
   writeln(i, ' ', 7, ' ', b, ' ', not b, ' ', 'c', 'hello':3);
   writeln('[', i:6, '] [', b:7, '] [', 'x':4, '] [', 'abc':0, ']');
   for i := 0 to 19 do writeln('[', r:i, '] [', -r:i, ']');
   writeln(r, ' ', -r, ' ', 0.0, ' ', -0.0);
   writeln(1/3, ' ', 2/3:12, ' ', 1e-30, ' ', 6.02e23);
   writeln(r:0:0, ' ', r:1:1, ' ', -r:12:3, ' ', r:3:8);
   writeln(1/3:0:15, ' ', 2/3:0:20, ' ', 123456.123456789:0:9);
   writeln(1e20:0:0, ' ', 1e15:0:2, ' ', 0.000123:0:6);
   writeln(999999.6:9, ' ', 9.96:9, ' ', 1e-10:0:3, ' ', -1e-10:0:3);
   writeln(3.0:1:0, ' ', 2.71828:0:4, ' ', -2.71828:10:2)
end.
