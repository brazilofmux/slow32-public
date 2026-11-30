program procparms(output);
{ procedural and functional parameters: passing global and nested
  routines (which keep reaching their own block's variables), a formal
  passed on, functions of reals, recursion through a parameter }
var total: integer;

function twice(x: integer): integer;
begin
   twice := 2 * x
end;

function square(x: integer): integer;
begin
   square := x * x
end;

procedure apply(function f(v: integer): integer; n: integer);
var i: integer;
begin
   for i := 1 to n do write(f(i):4);
   writeln
end;

procedure applyon(function g(v: integer): integer);
begin
   apply(g, 3)
end;

function integrate(function f(x: real): real; a, b: real;
                   n: integer): real;
var h, s: real; i: integer;
begin
   h := (b - a) / n;
   s := (f(a) + f(b)) / 2;
   for i := 1 to n - 1 do s := s + f(a + i * h);
   integrate := s * h
end;

function mysin(x: real): real;
begin
   mysin := sin(x)
end;

function cube(x: real): real;
begin
   cube := x * x * x
end;

procedure each(procedure p(k: integer); lo, hi: integer);
var k: integer;
begin
   for k := lo to hi do p(k)
end;

procedure counter(base: integer);
var count: integer;
   procedure bump(k: integer);
   begin
      count := count + k + base;
      total := total + 1
   end;
begin
   count := 0;
   each(bump, 1, 4);
   writeln('count ', count:1)
end;

function fact(n: integer;
              function self(m: integer;
                            function s(q: integer): integer): integer
             ): integer;
begin
   if n = 0 then fact := 1 else fact := n * self(n - 1, twice)
end;

function f2(m: integer; function s(q: integer): integer): integer;
begin
   if m = 0 then f2 := 1 else f2 := m * f2(m - 1, s)
end;

begin
   total := 0;
   apply(twice, 5);
   apply(square, 5);
   applyon(square);
   writeln(integrate(cube, 0, 2, 100):10:6,
           integrate(mysin, 0, 3.14159265358979, 1000):10:6);
   counter(10);
   counter(100);
   writeln('total ', total:1);
   writeln(fact(5, f2):1)
end.
