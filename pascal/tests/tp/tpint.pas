program tpint;
{ Turbo's integers: types, widths, wrapping, constants folded in 32
  bits, records packed to the byte; held to TP 5.5 }
type r1 = record a: byte; b: integer; c: char end;
     r2 = record a: byte; b: longint end;
var b1, b2: byte; s1, s2: shortint; i1, i2: integer; w1, w2: word;
    l: longint;
begin
  b1 := 200; b2 := 100; writeln(b1 + b2, ' ', b1 * b2, ' ', b2 - b1);
  s1 := 100; s2 := 100; writeln(s1 + s2, ' ', s1 * s2);
  i1 := 30000; i2 := 30000; writeln(i1 + i2, ' ', i1 * 3);
  w1 := 40000; w2 := 40000; writeln(w1 + w2, ' ', w1 - 50000);
  writeln(i1 + w1, ' ', -1 + w1, ' ', w1 * 2);
  l := i1 + i2; writeln(l);
  l := i1; l := l + i2; writeln(l);
  writeln(40000 + 1, ' ', 32767 + 1, ' ', maxint + 1);
  i1 := -1; w1 := i1; writeln(w1);
  w1 := 65535; i1 := w1; writeln(i1);
  l := 100000; i1 := l; writeln(i1, ' ', 70000 div 3);
  writeln(sizeof(byte), sizeof(shortint), sizeof(integer), sizeof(word),
    sizeof(longint), sizeof(r1), sizeof(r2), sizeof(boolean),
      sizeof(char));
  writeln(maxint, ' ', maxlongint, ' ', $FF, ' ', $FFFF, ' ',
      $7FFFFFFF, ' ', -$10);
  writeln(1 shl 15, ' ', 1 shl 16, ' ', $8000 shr 1, ' ', -16 shr 2,
      ' ', 5 xor 3, ' ', not 0, ' ', not $FF);
  i1 := -16; writeln(i1 shr 2, ' ', i1 shl 1, ' ', i1 div 3, ' ',
      i1 mod 3);
  l := -16; writeln(l shr 2, ' ', hi(1000), ' ', lo(1000), ' ',
      swap(1000));
  writeln(abs(-32768), ' ', sqr(200), ' ', sqr(i1), ' ',
      ord('A') * 300);
  b1 := 255; inc(b1); writeln(b1); s1 := 127; inc(s1); writeln(s1)
end.
