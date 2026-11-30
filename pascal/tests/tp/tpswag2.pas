program tpswag2;
{ what SWAG's runs found (docs/plans/swag.md, S3): Val stores its code
  and then its value; Truncate; a DOS path's \ is a directory, and an
  open's error says what was missing (3 the path, 2 the file); CON is
  the console and NUL nothing; a real divided by zero is run-time
  error 200 }
var f: file of integer; t: text; i, n: integer; a, b: real;
begin
  val('', i, i); write(i, ' ');
  val('7', i, i); write(i, ' ');
  val('7z', i, i); writeln(i);
  assign(f, 'tpswag2.dat'); rewrite(f);
  for i := 1 to 10 do write(f, i);
  seek(f, 4); truncate(f); writeln(filesize(f));
  reset(f);
  while not eof(f) do begin read(f, n); write(n, ' ') end;
  writeln;
  close(f); erase(f);
  {$I-}
  assign(t, '\nosuchdir\x.txt'); reset(t); write(ioresult, ' ');
  assign(t, 'nosuchfile.txt'); reset(t); write(ioresult, ' ');
  assign(t, 'nosuchdir\x.txt'); rewrite(t); writeln(ioresult);
  {$I+}
  assign(t, 'NUL'); rewrite(t); writeln(t, 'nothing'); close(t);
  assign(t, 'con'); rewrite(t); writeln(t, 'the console'); close(t);
  a := 1; b := 0;
  writeln(a / 4:0:2);
  writeln(a / b:0:2)
end.
