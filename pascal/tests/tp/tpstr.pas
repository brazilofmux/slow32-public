program tpstr;
{ Turbo's strings: string[n] and its truncation, +, comparisons,
  length, copy, pos, insert, delete, str, val, concat, s[0]; held to
  TP 5.5 at the edges (pos('', s) is 1, copy from 0, val's codes) }
var a: string; b: string[5]; c: char; i, code: integer; r: real;
      l: longint;
    w: word;
function twice(x: string): string; begin twice := x + x end;
procedure grow(var x: string); begin x := x + '!' end;
begin
  a := 'Hello'; b := 'abcdefgh'; c := 'x';
  writeln(a, '|', b, '|', length(a), ' ', length(b), ' ', ord(b[0]),
      ' ', sizeof(b));
  a := a + ', ' + 'world' + c; writeln(a, ' ', length(a));
  writeln(copy(a, 3, 4), '|', copy(a, 10, 100), '|', copy(a, 50, 2),
      '|', copy(a, 0, 3), '|');
  writeln(pos('lo', a), ' ', pos('zz', a), ' ', pos('', a), ' ',
      pos('o', a));
  b := 'abc'; insert('XY', b, 2); writeln(b); insert('12345', b, 3);
      writeln(b);
  a := 'abcdef'; delete(a, 2, 3); writeln(a); delete(a, 3, 100);
      writeln(a); delete(a, 10, 1); writeln(a);
  writeln('abc' < 'abd', ' ', 'ab' < 'abc', ' ', 'b' > 'abc', ' ',
      '' = '', ' ', 'a' = c, ' ', 'x' = c);
  a := 'q'; writeln(a = 'q', ' ', c + c, ' ', length(c + 'yz'));
  str(42, a); writeln('[', a, ']'); str(-42:6, a); writeln('[', a, ']');
  str(3.5:8:2, a); writeln('[', a, ']'); str(1.5, a); writeln('[', a,
      ']');
  val('123', i, code); writeln(i, ' ', code); val('12x3', i, code);
      writeln(i, ' ', code);
  val(' 77', i, code); writeln(i, ' ', code); val('', i, code);
      writeln(code);
  val('3.25', r, code); writeln(r:0:3, ' ', code); val('1e3', r,
      code); writeln(r:0:1, ' ', code);
  val('70000', l, code); writeln(l, ' ', code); val('-5', w, code);
      writeln(w, ' ', code);
  a := twice('ab'); writeln(a); grow(a); writeln(a);
  a := concat('one', 'two', 'three'); writeln(a, ' ', concat(c, 'z'));
  a := ''; for i := 1 to 300 do a := a + 'x'; writeln(length(a));
  a := 'hello'; a[1] := 'J'; a[0] := chr(3); writeln(a, ' ', length(a));
  b := 'xy'; writeln(b:5, '|', b:1, '|');
  a := 'Pascal'; for i := length(a) downto 1 do write(a[i]); writeln;
  writeln(upcase(a[2]), ' ', a[length(a)])
end.
