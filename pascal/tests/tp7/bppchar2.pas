program bppchar2;
{ more of BP 7's PChar: Inc and Dec of one, a zero-based char array
  in arithmetic and in a string expression (up to its #0), as a typed
  constant given fewer characters, and read into (as Readln of a PChar
  reads) }
uses strings;
var buf: array [0..39] of char; p: pchar; t: text; s: string;
    tab: array [0..9] of char;
const digits: array [0..15] of char = '0123456789ABCDEF';
      short: array [0..9] of char = 'abc';
begin
  strcopy(buf, 'hello there');
  p := buf;
  inc(p, 6); writeln(p);
  dec(p); writeln(p);
  inc(p); inc(p); writeln(p);
  writeln(strpas(buf + 1), ' ', buf + 6);
  s := buf + 'x'; writeln(s);
  writeln(digits[10], digits[15], ' ', short, ' ', strlen(short));
  assign(t, 'pc2.txt'); rewrite(t);
  writeln(t, 'a line'); writeln(t, 'two');
  close(t); reset(t);
  readln(t, buf); writeln('[', buf, '] ', strlen(buf));
  readln(t, buf); writeln('[', buf, ']');
  close(t); erase(t)
end.
