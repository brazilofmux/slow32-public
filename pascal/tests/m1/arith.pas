program arith(output);
{ integer arithmetic, run-time and folded, signs of div and mod }
var a, b, c, i: integer;
begin
   a := -17; b := 5;
   writeln(a div b:1, ' ', a mod b:1, ' ', -a div b:1, ' ', -a mod b:1);
   writeln(17 div (-5):1, ' ', (-17) div 5:1, ' ', (-17) mod 5:1);
   for i := -7 to 7 do write(i mod 3:3);
   writeln;
   for i := -7 to 7 do write(i div 3:3);
   writeln;
   c := maxint;
   writeln(c:1, ' ', -c:1, ' ', c div 7:1, ' ', c mod 7:1);
   a := 123456789;
   writeln(a * 10:1, ' ', a + 2000000000 - 2000000000:1);
   writeln(abs(-5):1, ' ', abs(a - 2 * a):1, ' ', sqr(b):1, ' ',
           sqr(-b):1);
   writeln(succ(b):1, ' ', pred(b):1, ' ', ord(odd(b)):1, ' ',
           ord(odd(-b)):1, ' ', ord(odd(b + 1)):1);
   writeln(1 + 2 * 3 - 4 div 2:1, ' ', (1 + 2) * (3 - 4) div 2:1, ' ',
           2 - 3 - 4:1);
   a := 3; b := 4; c := 5;
   writeln(a * b + b * c + c * a:1, ' ', a - (b - (c - (a - b))):1);
   writeln(4096:1, ' ', -4096:1, ' ', 2047:1, ' ', 2048:1, ' ', -2048:1,
           ' ', -2049:1, ' ', 1048575:1, ' ', -1048577:1)
end.
