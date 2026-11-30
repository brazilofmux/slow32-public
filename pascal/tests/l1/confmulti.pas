program confmulti(output);
{ hand-checked: FPC 3.2.2 has no conformant arrays.  Answers worked out
  without them are printed beside those worked out with them }
type mat = array [1..3, 0..3] of integer;
     mat2 = array [1..3] of array [0..3] of integer;
     row = array [0..3] of integer;
     sq = array [1..3, 1..3] of real;
     name = packed array [1..8] of char;
var m, n: mat; p: mat2; q: row; a, b, c: sq;
    i, j, t: integer; nm: name;

{ the abbreviated form }
function total(var x: array [l1..h1: integer;
               l2..h2: integer] of integer): integer;
var i, j, s: integer;
begin
   s := 0;
   for i := l1 to h1 do
      for j := l2 to h2 do s := s + x[i, j] * (i + j);
   total := s
end;

{ the full form: each row passed on to a one-dimensional schema }
function rowsum(var r: array [lo..hi: integer] of integer): integer;
var k, s: integer;
begin
   s := 0;
   for k := lo to hi do s := s + r[k];
   rowsum := s
end;

function rows(var x: array [l1..h1: integer] of
                       array [l2..h2: integer] of integer): integer;
var i, s: integer;
begin
   s := 0;
   for i := l1 to h1 do s := s * 10 + rowsum(x[i]) mod 10;
   rows := s
end;

{ passed on whole, to a variable schema }
function again(var x: array [a1..b1: integer;
               a2..b2: integer] of integer): integer;
begin
   again := total(x) + rows(x)
end;

{ one specification, three arrays of one type: assignment between them }
procedure mul(var x, y, z: array [lo..hi: integer;
              lo2..hi2: integer] of real);
var i, j, k: integer; s: real;
begin
   for i := lo to hi do
      for j := lo2 to hi2 do begin
         s := 0;
         for k := lo2 to hi2 do s := s + x[i, k] * y[k, j];
         z[i, j] := s
      end;
   x := z;
   x[lo, lo2] := x[lo, lo2] + 1000;
   y[hi] := z[lo]
end;

{ a value conformant array, its copy recursed on }
function rev(var s: packed array [lo..hi: integer] of char;
             k: integer): integer;
var c: char;
begin
   if k > (hi - lo) div 2 then rev := 0
   else begin
      c := s[lo + k];
      s[lo + k] := s[hi - k];
      s[hi - k] := c;
      write(s[lo + k], s[hi - k]);
      rev := 1 + rev(s, k + 1);
      write(s[lo + k])
   end
end;

{ each activation's copy stays its own while deeper ones make theirs }
procedure vrec(s: packed array [lo..hi: integer] of char; k: integer);
var j: integer;
begin
   s[lo + k] := '*';
   if k < 3 then vrec(nm, k + 1);
   for j := lo to hi do write(s[j]);
   write(' ')
end;

procedure show(s: packed array [lo..hi: integer] of char);
var k: integer;
begin
   write('[');
   for k := lo to hi do write(s[k]);
   write(']', lo:1, ' ', hi:1)
end;

procedure fwd(var x: array [lo..hi: integer] of integer; v: integer);
   forward;
procedure fwd;
var k: integer;
begin
   for k := lo to hi do x[k] := v - k
end;

procedure apply(procedure f(var x: array [l..h: integer] of integer;
                            v: integer);
                var y: array [a..b: integer] of integer);
begin
   f(y, 100)
end;

begin
   for i := 1 to 3 do
      for j := 0 to 3 do begin
         m[i, j] := i * 10 + j;
         p[i][j] := i + j * j
      end;
   t := 0;
   for i := 1 to 3 do
      for j := 0 to 3 do t := t + m[i, j] * (i + j);
   writeln('total m ', total(m):6, ' ', t:6);
   t := 0;
   for i := 1 to 3 do
      for j := 0 to 3 do t := t + p[i, j] * (i + j);
   writeln('total p ', total(p):6, ' ', t:6);
   writeln('rows m  ', rows(m):6, ' ', 666:6);
   writeln('rows p  ', rows(p):6, ' ', 826:6);
   writeln('again m ', again(m):6, ' ', total(m) + 666:6);
   for i := 1 to 3 do
      for j := 1 to 3 do begin
         a[i, j] := i + j;
         b[i, j] := ord(i = j) * 2
      end;
   mul(a, b, c);
   for i := 1 to 3 do begin
      for j := 1 to 3 do write(a[i, j]:7:1);
      write('  ');
      for j := 1 to 3 do write(b[i, j]:5:1);
      writeln
   end;
   nm := 'abcdefgh';
   t := rev(nm, 0);
   writeln(' ', t:1, ' ', nm);
   nm := 'abcdefgh';
   vrec(nm, 0);
   writeln(nm);
   show('conformant'); show(nm); show('xy');
   writeln;
   fwd(q, 50);
   for j := 0 to 3 do write(q[j]:4);
   writeln;
   apply(fwd, q);
   for j := 0 to 3 do write(q[j]:4);
   writeln;
   n := m;
   fwd(n[2], 7);
   for j := 0 to 3 do write(n[2, j]:4, m[2, j]:4);
   writeln
end.
