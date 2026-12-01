program bppchar;
{ BP 7's PChar and Strings unit: literals and zero-based char arrays
  as PChar, p[i], p + n, p - q, Write of a PChar and of a zero-based
  array (up to its #0), and the unit's functions }
uses strings;
var buf: array [0..79] of char; p, q: pchar; s: string; n: integer;
begin
  strcopy(buf, 'Hello');
  strcat(buf, ', world');
  writeln(buf, ' ', strlen(buf));
  p := buf;
  writeln(p[0], p[7], ' ', strpas(p + 7));
  q := strscan(p, 'o'); writeln(q - p, ' ', strpas(q));
  q := strrscan(p, 'o'); writeln(q - p);
  writeln(strpos(p, 'wor') - p, ' ', strpos(p, 'xyz') = nil);
  writeln(strcomp('abc', 'abd') < 0, ' ', stricomp('ABC', 'abc'), ' ',
          strlcomp('abcx', 'abcy', 3));
  strupper(buf); writeln(buf);
  strlower(buf); writeln(buf);
  strpcopy(buf, 'from a string'); writeln(buf, ' ', strlen(buf));
  strlcopy(buf, 'truncated text', 5); writeln(buf);
  q := strnew('on the heap'); writeln(q, ' ', strlen(q)); strdispose(q);
  writeln(strnew('') = nil);
  p := 'a literal';
  writeln(p, ' ', p[2]);
  n := 0; while p[n] <> #0 do inc(n); writeln(n);
  writeln(strend(p) - p, ' ', strecopy(buf, 'xy') - buf);
  writeln(p:12, '|')
end.
