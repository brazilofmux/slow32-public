program tppackv;
{ Turbo: parts of packed structures, and tags, are variables like any }
var
   b: packed array[1..2] of char;
   p: packed record c: char; i: integer end;
   t: record case k: integer of 1: (x: integer) end;
procedure q(var c: char);
begin
   c := 'q'
end;
procedure n(var i: integer);
begin
   i := 9
end;
begin
   q(b[1]); q(p.c); p.i := 4; inc(p.i, 3); n(t.k);
   with p do n(i);
   writeln(b[1], p.c, p.i, t.k)
end.
