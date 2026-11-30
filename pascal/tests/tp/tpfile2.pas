program tpfile2;
{ Turbo's files: the console as assign(f, ''); typed files of integers;
  reading at the end (^Z, eoln and eof true, readln no error); a
  pending I/O error suppresses later I/O, the screen's too; $I+ ends
  the program with TP's runtime error 2 }
var t: text; n: file of integer; i, k: integer; c: char; s: string;
    con: text; w: word;
begin
  assign(con, ''); rewrite(con); writeln(con, 'to the console');
      close(con);
  assign(n, 'NUMS.DAT'); rewrite(n);
  for i := 1 to 6 do begin k := i * i - 10; write(n, k) end;
  close(n); reset(n);
  writeln(filesize(n), ' ', eof(n));
  while not eof(n) do begin read(n, k); write(k, ' ') end;
      writeln(eof(n));
  {$I-} read(n, k); writeln('past end: ', IOResult); seek(n, 10);
      writeln('seek far: ', IOResult);
  seek(n, 6); writeln('seek end: ', IOResult, ' ', eof(n)); {$I+}
  seek(n, 0); read(n, k); seek(n, 3); write(n, k); close(n);
  reset(n); for i := 1 to 6 do begin read(n, k); write(k, ' ') end;
      writeln; close(n);
  assign(t, 'T.TXT'); rewrite(t); writeln(t, '  12  -7'); writeln(t,
      'abc'); write(t, 'last'); close(t);
  reset(t); read(t, i, k); writeln(i, ' ', k, ' ', eoln(t)); readln(t);
  read(t, c); writeln(c, ' ', ord(c)); readln(t, s); writeln('[', s,
      ']');
  readln(t, s); writeln('[', s, '] ', eof(t), ' ', eoln(t));
  read(t, c); writeln(ord(c)); readln(t); writeln(eof(t));
  close(t);
  {$I-} close(t); writeln('second close: ', IOResult);
  reset(t); write(t, 'x'); write(t, 'y'); writeln('chained: ',
      IOResult, ' ', IOResult); close(t);
  assign(t, 'NONE.TXT'); erase(t); writeln('erase missing: ', IOResult);
  {$I+}
  writeln('now halting');
  reset(t);
  writeln('not reached')
end.
