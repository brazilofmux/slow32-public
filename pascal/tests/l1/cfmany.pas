program cfmany(output);
{ hand-checked: conformant arrays, three words each, past the registers
  there are for arguments }
var
   v: array [1..4] of integer;
   w: array [3..5] of integer;
   x: real;
procedure conf(a: array [l1..h1: integer] of integer;
               b: array [l2..h2: integer] of integer;
               c: array [l3..h3: integer] of integer;
               d: array [l4..h4: integer] of integer;
               e: array [l5..h5: integer] of integer;
               f: array [l6..h6: integer] of integer; g: real);
begin
   writeln(a[l1]:1, b[h2]:1, c[l3]:1, d[h4]:1, e[l5]:1, f[h6]:1, g:4:1)
end;
begin
   v[1] := 1; v[2] := 2; v[3] := 3; v[4] := 4;
   w[3] := 5; w[4] := 6; w[5] := 7;
   x := 2;
   conf(v, v, w, w, v, w, x * (x + 0.25))
end.
