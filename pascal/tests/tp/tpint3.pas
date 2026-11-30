program tpint3;
{ Turbo's integers: not, succ and pred in the operand's own type;
  narrow results, parameters, loops, fields and elements }
type rec = record b: byte; w: word; s: shortint; c: char;
      l: longint end;
     colour = (red, green, blue);
var b: byte; w: word; s: shortint; i: integer; l: longint; c: char;
    r: rec; a: array [1..4] of byte; e: colour; t: integer;
function fb(x: byte): byte; begin fb := x + 1 end;
function fw(x: word): word; begin fw := x * 2 end;
function fs(x: shortint): shortint; begin fs := x - 1 end;
function fi(x: integer): integer; begin fi := x * x end;
procedure pv(var x: byte; var y: integer); begin x := x + 10;
      y := y * 2 end;
begin
  b := 0; w := 0; s := 0;
  writeln(not b, ' ', -b, ' ', not s, ' ', not w, ' ', -w);
  b := 255; s := 127; w := 65535; i := 32767;
  writeln(succ(b), ' ', pred(0 * b), ' ', succ(s), ' ', succ(w), ' ',
      succ(i));
  writeln(fb(255), ' ', fw(40000), ' ', fs(-128), ' ', fi(300));
  b := 250; i := 20000; pv(b, i); writeln(b, ' ', i);
  t := 0; for b := 0 to 255 do t := t + b; writeln(t);
  l := 0; for w := 65530 to 65535 do l := l + w; writeln(l);
  r.b := 200; r.w := 60000; r.s := -100; r.c := 'z'; r.l := -5;
  writeln(r.b + r.w, ' ', r.s * r.b, ' ', r.c, ' ', r.l * r.s, ' ',
      sizeof(r));
  for b := 1 to 4 do a[b] := b * 70;
      writeln(a[1] + a[2] + a[3] + a[4], ' ', a[4]);
  e := blue; dec(e); writeln(ord(e)); inc(e, 1); writeln(ord(e));
  c := 'a'; inc(c, 2); writeln(c); inc(l, 1000000); dec(i, -5);
      writeln(l, ' ', i);
  w := 1000; s := -3; writeln(w div s, ' ', w mod s, ' ', s * w, ' ',
      w > s, ' ', s < w);
  b := 200; s := -56; writeln(b = 200, ' ', s < b, ' ', b + s, ' ',
      hi(w), ' ', lo(w), ' ', swap(w));
  i := -2; writeln(i shl 14, ' ', i shr 14, ' ', i and $FF, ' ',
      i or 1, ' ', i xor -1);
  l := $12345678; writeln(hi(l), ' ', lo(l), ' ', l shr 16, ' ',
      l and $FFFF, ' ', l shl 4);
  case b of 200: writeln('two hundred') end;
  writeln(sizeof(b), sizeof(w), sizeof(c), sizeof(e), sizeof(a),
      sizeof(colour), sizeof(rec))
end.
