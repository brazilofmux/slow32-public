program nested(output);
{ nested procedures reaching outer locals through the static links,
  variable parameters at several levels, recursion }
var g, i, j: integer;

procedure a(x: integer);
var la: integer;
   procedure b(y: integer);
   var lb: integer;
      procedure c(z: integer);
      begin
         la := la + z; lb := lb + z; g := g + z;
         if z > 0 then c(z - 1)
      end;
   begin
      lb := y;
      c(3);
      writeln('b: ', lb:1, ' ', la:1)
   end;
   procedure d;
   begin
      b(la)
   end;
begin
   la := x;
   b(10);
   d;
   writeln('a: ', la:1)
end;

procedure swap(var p, q: integer);
var t: integer;
begin
   t := p; p := q; q := t
end;

procedure twice(var v: integer);
   procedure inc1(var w: integer);
   begin
      w := w + 1
   end;
begin
   inc1(v); inc1(v)
end;

function fib(n: integer): integer;
begin
   if n < 2 then fib := n else fib := fib(n - 1) + fib(n - 2)
end;

function ack(m, n: integer): integer;
begin
   if m = 0 then ack := n + 1
   else if n = 0 then ack := ack(m - 1, 1)
   else ack := ack(m - 1, ack(m, n - 1))
end;

begin
   g := 0;
   a(100);
   writeln('g: ', g:1);
   i := 1; j := 2;
   swap(i, j);
   writeln(i:1, ' ', j:1);
   twice(i);
   writeln(i:1);
   writeln(fib(20):1, ' ', ack(2, 3):1)
end.
