program headrep;
{ a heading written again at the body, with BP 7's parameters }
type
   obj = object
      n: integer;
      constructor init(k: integer);
      procedure show(const s: string; var t);
   end;
function sum(const a: array of integer; b: byte): integer; forward;
procedure fill(var a: array of char; c: char); forward;
constructor obj.init(k: integer);
begin
   n := k
end;
procedure obj.show(const s: string; var t);
begin
   writeln(s, n, ' ', integer(t))
end;
function sum(const a: array of integer; b: byte): integer;
var
   i, t: integer;
begin
   t := b;
   for i := 0 to high(a) do t := t + a[i];
   sum := t
end;
procedure fill(var a: array of char; c: char);
var
   i: integer;
begin
   for i := 0 to high(a) do a[i] := c
end;
var
   v: array [1..3] of integer;
   w: array [1..4] of char;
   o: obj;
begin
   v[1] := 1; v[2] := 2; v[3] := 3;
   writeln(sum(v, 200));
   fill(w, 'x');
   writeln(w[1], w[4]);
   o.init(5);
   o.show('n = ', v[2])
end.
