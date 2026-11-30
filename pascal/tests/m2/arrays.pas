program arrays(output);
{ arrays: any ordinal index, several dimensions, packed char arrays,
  whole-array assignment and comparison, arrays as parameters }
type vec = array [1..5] of integer;
     grid = array [0..2, 0..3] of integer;
     name = packed array [1..6] of char;
     color = (red, green, blue);
var v, u: vec; g: grid; n, m: name; i, j: integer;
    cnt: array [color] of integer; c: color;
    flags: array [char] of boolean; ch: char;
    big: array [-3..3] of integer;

function sum(a: vec): integer;
var k, t: integer;
begin
   t := 0;
   for k := 1 to 5 do t := t + a[k];
   a[1] := 999;                 { a copy: the caller's is untouched }
   sum := t
end;

procedure fill(var a: vec; x: integer);
var k: integer;
begin
   for k := 1 to 5 do a[k] := x * k
end;

begin
   fill(v, 3);
   writeln(sum(v):1, ' ', v[1]:1, ' ', v[5]:1);
   u := v;
   u[2] := 0;
   writeln(u[2]:1, ' ', v[2]:1);
   for i := 0 to 2 do
      for j := 0 to 3 do g[i, j] := i * 10 + j;
   writeln(g[2, 3]:1, ' ', g[1][2]:1, ' ', g[0, 0]:1);
   n := 'pascal';
   m := n;
   m[1] := 'P';
   writeln(n, ' ', m, ' ', n[3], ord(n = m):2, ord(n > m):2,
           ord(m < n):2);
   if n = 'pascal' then writeln('equal to the literal');
   for c := red to blue do cnt[c] := ord(c) * 100;
   writeln(cnt[green]:1, ' ', cnt[blue]:1);
   for ch := chr(0) to chr(255) do flags[ch] := false;
   flags['x'] := true;
   writeln(ord(flags['x']):1, ord(flags['y']):2);
   for i := -3 to 3 do big[i] := i * i;
   writeln(big[-3]:1, ' ', big[0]:1, ' ', big[3]:1);
   i := 4;
   writeln(v[i]:1, ' ', v[i - 1] + v[i + 1]:1);
   writeln(n:3, '|', n:8, '|')
end.
