program reals(output);
{ reals: literals, arithmetic, integers mixed in, comparisons, the
  functions, real parameters and results in every word position, reals
  in records and arrays; fixed-point output only (FPC writes e-format
  its own way) }
type pt = record x, y: real end;
var a, b, c: real; i, j: integer; p: pt; v: array [1..4] of real;

function hyp(x, y: real): real;
begin
   hyp := sqrt(sqr(x) + sqr(y))
end;

function mix(i: integer; r: real; j: integer; s: real;
             k: integer): real;
begin
   mix := i + r * j - s / k
end;

function many(a, b, c, d: integer; e: real; f: integer; g: real;
              h: real): real;
begin
   many := a + b + c + d + e + f + g + h
end;

procedure halve(var r: real; var n: integer);
begin
   r := r / 2;
   n := n + 1
end;

procedure scale(var q: pt; f: real);
begin
   q.x := q.x * f;
   q.y := q.y * f
end;

begin
   a := 1.5; b := -2.25; c := 1e3;
   writeln(a:8:3, b:8:3, c:10:2, 3.0e-2:8:4, 12.5E1:8:1);
   writeln(a + b:8:3, a - b:8:3, a * b:8:3, a / b:8:4);
   i := 7; j := 2;
   writeln(i / j:6:2, i + a:6:2, a * i:6:2, i - b:6:2, 10 / 4:6:2);
   writeln(ord(a < b):1, ord(a > b):2, ord(a = 1.5):2, ord(a <> 1.5):2,
           ord(a <= 1.5):2, ord(a >= 2):2, ord(i > a):2);
   writeln(trunc(3.7):3, trunc(-3.7):3, round(3.5):3, round(-3.5):3,
           round(2.4999):3, round(-0.5):3);
   writeln(abs(b):6:2, sqr(b):8:4, sqrt(16.0):6:2, sqrt(2):10:6);
   writeln(sin(0):8:5, cos(0):8:5, exp(1):10:6, ln(10):10:6,
           arctan(1) * 4:10:6);
   writeln(hyp(3, 4):6:2, hyp(5.0, 12):6:2);
   writeln(mix(1, 2.5, 3, 4.5, 5):8:3);
   writeln(many(1, 2, 3, 4, 0.5, 6, 0.25, 0.125):10:4);
   p.x := 1.25; p.y := -3;
   scale(p, 2);
   writeln(p.x:6:2, p.y:6:2);
   halve(p.x, i);
   halve(c, i);
   writeln(p.x:6:3, i:3);
   for i := 1 to 4 do v[i] := i / 8;
   c := 0;
   for i := 1 to 4 do c := c + v[i];
   writeln(c:8:4, v[3]:8:4);
   a := -a;
   c := 1;
   writeln(a:8:3, -a:8:3, -(-2.5):6:2, c / 3:12:9, 0.1 + 0.2:20:17);
   writeln(123456789.125:16:3, -0.000123:12:6, 1e-5:10:5, 2.5e10:16:1)
end.
