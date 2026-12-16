program deepexpr(output);
{ more values waiting than the machine has registers for them: nested
  expressions and indexes, and calls with many parameters }
type
   vec = array [1..4] of integer;
var
   x, y: real;
   k, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10: integer;
   v: vec;
   s: set of char;
procedure nine(a, b, c, d, e, f, g, h, i: real);
begin
   writeln(a:3:1, b:3:1, c:3:1, d:3:1, e:3:1, f:3:1, g:3:1, h:3:1,
           i:3:1)
end;
function mixed(a: integer; b: real; c: char; d: boolean; e: real;
               var f: integer; g: vec; h, i, j, k: real; l: char;
               m: integer; n: real; function p(x: real): real;
               q: integer): real;
begin
   writeln(a:1, b:4:1, c, ord(d):1, e:4:1, f:2,
           g[4]:2, h:4:1, i:4:1, j:4:1,
           k:4:1, l, m:1, n:4:1, p(n):5:1, q:2);
   f := f + 1;
   mixed := a + q
end;
function twice(x: real): real;
begin
   twice := x * 2
end;
begin
   x := 2;
   y := 1 + x * (2 + x * (3 + x * (4 + x * (5 + x * (6 + x * (7 + x *
        (8 + x * (9 + x * (10 + x * (11 + x * 12))))))))));
   writeln(y:3:1);
   y := x - (x - (x - (x - (x - (x - (x - (x - (x - (x - 1)))))))));
   writeln(y:3:1);
   for k := 1 to 4 do v[k] := k mod 4 + 1;
   k := 1;
   writeln(v[v[v[v[v[v[v[v[v[v[v[v[k]]]]]]]]]]]]:1);
   k := k + (k + (k + (k + (k + (k + (k + (k + (k + (k + (k + (k + (k +
        (k + (k + (k + (k + (k + (k + (k + (k + 1))))))))))))))))))));
   writeln(k:1);
   nine(1, x, x + 1, x + x, 5, x * 3, 7, x * x * x, 9);
   k := 3;
   y := 100 + (x + mixed(k + 1, x / 4, 'c', k = 3, x, k, v, x, x + 1,
        x * (x + (x + (x + x))), 7.5, 'z', k * k, -x, twice, 42));
   writeln(y:3:1, k:2);
   s := ['a', chr(ord('a') + k)];
   for i1 := 1 to 1 do for i2 := 1 to 1 do for i3 := 1 to 1 do
   for i4 := 1 to 1 do for i5 := 1 to 1 do for i6 := 1 to 1 do
   for i7 := 1 to 1 do for i8 := 1 to 1 do for i9 := 1 to 1 do
   for i10 := 1 to 2 do begin
      y := x * (x + i10 * (x + i9 * (x + i8 / (x + 2))));
      if (y > 1) and ((i1 = 1) and (chr(ord('a') + k) in s)) then
         writeln(y:1:2, v[v[i10] + (i1 - i2)]:2)
   end
end.
