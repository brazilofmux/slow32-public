program tpset8;
{ a set variable has the bytes its base type needs: an element put in
  one of the others is dropped; an element is an integer's low byte }
type
   s8 = set of 8..20;
   day = (mon, tue, wed);
const
   c: s8 = [9, 10];
var
   s: set of 1..5;
   t, u: set of 0..40;
   b: set of byte;
   r, q: record s: s8; b: byte end;
   a: array [1..3] of s8;
   d: set of day;
   x: day;
   i, j: integer;
procedure p(v: s8);
begin
   writeln(3 in v, ' ', 9 in v, ' ', 23 in v, ' ', 24 in v)
end;
begin
   i := 7;
   s := [i];
   writeln(7 in s, ' ', i in s);
   i := 20;
   s := [2, i];
   writeln(20 in s, ' ', 2 in s, ' ', i in s);
   t := [3, 7, 30];
   s := t;
   u := s;
   writeln(7 in u, ' ', 30 in u, ' ', u = [3, 7]);
   i := 3;
   p([i, 9, 23, 24]);
   q.s := [i, 9];
   r := q;
   a[2] := [i, 9];
   a[1] := a[2] + [i];
   writeln(3 in r.s, ' ', 9 in r.s, ' ', 3 in a[1], ' ', a[1] = [9]);
   c := c + [i, 22];
   c := c * [0..255];
   c := c - [9];
   for i := 0 to 30 do
      if i in c then write(i, ' ');
   writeln;
   i := 300;
   j := -1;
   b := [i, 255];
   writeln(44 in b, ' ', i in b, ' ', j in b, ' ', i in [40..50]);
   i := 250;
   j := 300;
   b := [i..j];
   writeln(b = []);
   x := wed;
   d := [mon..x];
   writeln(succ(x) in d, ' ', d = [mon, tue, wed])
end.
