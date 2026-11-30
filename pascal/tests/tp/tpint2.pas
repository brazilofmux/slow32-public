program tpint2;
{ Turbo's integers: an operation is done in the smallest of integer,
  word and longint holding both operands (a constant, its own
  value) }
var i: integer; w: word; s: shortint; b: byte; l: longint;
begin
  w := 65000; writeln(w + 1000, ' ', w + 100, ' ', w * 2, ' ',
      w + (-1));
  i := 32000; writeln(i + 1000, ' ', i + 100, ' ', i + 40000, ' ',
      i * 2);
  s := 100; writeln(s + 100, ' ', s * 200, ' ', s + 300);
  b := 200; writeln(b * 200, ' ', b * 1000, ' ', b + 65000, ' ',
      b * b * b);
  i := 1000; writeln(swap(i), ' ', swap(1000), ' ', swap($E803), ' ',
      hi(-1), ' ', lo(-1));
  w := 1000; writeln(swap(w), ' ', -w, ' ', w - 2000, ' ', not w);
  i := -5; writeln(i * w, ' ', i + w, ' ', w div i);
  l := 70000; writeln(l + i, ' ', l * i, ' ', i - l);
  i := 200; writeln(i * i, ' ', i * i div 2, ' ', l * 0 + 40000);
  writeln(ord(true) + 32767, ' ', succ(32767), ' ', pred(-32768));
  i := 32767; inc(i); writeln(i); i := 32767; i := succ(i); writeln(i);
  inc(i, 10); dec(w, 2000); writeln(i, ' ', w);
  writeln(chr(65 + 256), ' ', ord(chr(300)), ' ', abs(i), ' ',
      -(-32768))
end.
