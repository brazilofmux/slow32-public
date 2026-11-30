program tpdos;
{ Turbo's Dos unit: fsplit (the extension from the first dot), packtime
  and unpacktime, held to TP 5.5; the clock and environment only for
  being sensible }
uses dos;
var dir: dirstr; name: namestr; ext: extstr; t: datetime; p: longint;
    y, m, d, w, h, mi, s, c: word;
procedure show(path: pathstr);
begin
  fsplit(path, dir, name, ext);
  writeln('[', dir, '] [', name, '] [', ext, ']')
end;
begin
  show('C:\TP\BIN\TURBO.EXE'); show('README'); show('a.b.c');
      show('\DIR\');
  show('X:NAME.TXT'); show('.profile'); show('dir\sub.d\file');
  t.year := 1989; t.month := 5; t.day := 2; t.hour := 23;
      t.min := 59; t.sec := 58;
  packtime(t, p); writeln(p);
  t.year := 0; unpacktime(p, t);
  writeln(t.year, ' ', t.month, ' ', t.day, ' ', t.hour, ' ', t.min,
      ' ', t.sec);
  unpacktime($12345678, t);
  writeln(t.year, ' ', t.month, ' ', t.day, ' ', t.hour, ' ', t.min,
      ' ', t.sec);
  getdate(y, m, d, w); gettime(h, mi, s, c);
  writeln((y >= 1980) and (m in [1..12]) and (d in [1..31]) and
      (w <= 6),
    ' ', (h <= 23) and (mi <= 59) and (s <= 59) and (c <= 99), ' ',
      doserror,
    ' ', envcount >= 0, ' ', getenv('NO_SUCH_VARIABLE_HERE') = '')
end.
