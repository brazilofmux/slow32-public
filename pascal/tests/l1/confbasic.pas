program confbasic(output);
{ hand-checked: FPC 3.2.2 has no conformant arrays.  Each answer is also
  worked out in the main program, without them, and printed beside it }
type colour = (red, green, blue, cyan, magenta);
     small = 1..20;
     vec = array [1..5] of integer;
     vec2 = array [-3..3] of integer;
     cvec = array [green..cyan] of integer;
     rvec = array [2..5] of real;
     chars = array ['a'..'f'] of char;
var v: vec; w: vec2; c: cvec; r: rvec; ch: chars;
    i, s: integer; k: colour; x: real; cc: char;

function sum(var a: array [lo..hi: integer] of integer): integer;
var s, k: integer;
begin
   s := 0;
   for k := lo to hi do s := s + a[k];
   sum := s
end;

{ a value conformant array is a copy: changing it leaves the actual
  alone }
function vsum(a: array [lo..hi: integer] of integer): integer;
var k: integer;
begin
   for k := lo + 1 to hi do a[k] := a[k] + a[k - 1];
   vsum := a[hi]
end;

procedure fill(var a: array [l..h: integer] of integer; base: integer);
var k: integer;
begin
   for k := l to h do a[k] := base + k * k
end;

{ bounds of an enumerated index type, read from a nested function }
function csum(var a: array [first..last: colour] of integer): integer;
   function inner: integer;
   var k: colour; s: integer;
   begin
      s := 0;
      for k := first to last do s := s + ord(k) * a[k];
      inner := s
   end;
begin
   csum := inner
end;

{ reals after the bound words: the pair alignment of the argument
  words }
function rdot(var a: array [lo..hi: small] of real; f: real;
              n: integer): real;
var k: integer; s: real;
begin
   s := 0;
   for k := lo to hi do s := s + a[k] * f;
   rdot := s + n
end;

procedure upper(var a: array [lo..hi: char] of char);
var k: char;
begin
   for k := lo to hi do a[k] := chr(ord(a[k]) - ord('a') + ord('A'))
end;

function width(var a: array [lo..hi: integer] of integer): integer;
begin
   width := hi - lo + 1
end;

begin
   for i := 1 to 5 do v[i] := i * 3;
   writeln('sum v   ', sum(v):4, ' ', 3 + 6 + 9 + 12 + 15:4);
   writeln('vsum v  ', vsum(v):4, ' ', 3 + 6 + 9 + 12 + 15:4);
   write('v kept  ');
   for i := 1 to 5 do write(v[i]:3);
   writeln;
   fill(w, 10);
   write('fill w  ');
   for i := -3 to 3 do write(w[i]:3);
   writeln;
   writeln('sum w   ', sum(w):4, ' ', 70 + 9 + 4 + 1 + 0 + 1 + 4 + 9:4);
   writeln('width   ', width(v):4, width(w):4);
   for k := green to cyan do c[k] := 10 * ord(k);
   writeln('csum c  ', csum(c):4, ' ', 1 * 10 + 2 * 20 + 3 * 30:4);
   for i := 2 to 5 do r[i] := i + 0.5;
   x := rdot(r, 2.0, 7);
   writeln('rdot r  ', x:6:2, ' ', (2.5 + 3.5 + 4.5 + 5.5) * 2 + 7:6:2);
   for cc := 'a' to 'f' do ch[cc] := chr(ord(cc) + 1);
   upper(ch);
   write('upper   ');
   for cc := 'a' to 'f' do write(ch[cc]);
   writeln(' BCDEFG');
   s := 0;
   for i := 1 to 5 do s := s + sum(v) div i;
   writeln('repeat  ', s:4, ' ', 45 + 22 + 15 + 11 + 9:4)
end.
