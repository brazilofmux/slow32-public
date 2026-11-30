program manyargs(output);
var r, x: integer;
{ more parameters than argument registers; calls inside expressions with
  registers live, so the caller spills }
function f(a, b, c, d, e, f1, g, h, i, j, k: integer): integer;
begin
   f := a + 2 * b + 3 * c + 4 * d + 5 * e + 6 * f1 + 7 * g + 8 * h +
        9 * i + 10 * j + 11 * k
end;

procedure p(a, b, c, d, e, f1, g, h, i, j: integer; var r: integer);
begin
   r := a - b + c - d + e - f1 + g - h + i - j
end;

function sq(x: integer): integer;
begin
   sq := x * x
end;

begin
   writeln(f(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11):1);
   p(10, 1, 9, 2, 8, 3, 7, 4, 6, 5, r);
   writeln(r:1);
   x := 3;
   writeln(x + sq(x + sq(x)) * (x - sq(2)) +
           f(x, sq(x), 1, 1, 1, 1, 1, 1, 1, sq(sq(x)), x):1);
   writeln((((((((((((((((x + 1) * 2) + 3) * 4) + 5) * 6) + 7) * 8) + 9)
                 - 10) + 11) - 12) + 13) - 14) + 15):1)
end.
