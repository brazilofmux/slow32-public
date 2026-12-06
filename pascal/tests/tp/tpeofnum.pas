program tpeofnum;
{ a number read at the end of a text file is 0, and no error, with
  I/O checking on or off; a real past range is IOResult 106 }
var t: text; i, c: integer; r: real;
begin
  assign(t, 'N.TXT'); rewrite(t);
  writeln(t, '1e9999'); writeln(t, '5'); close(t);
  {$I-}
  reset(t); read(t, r); c := ioresult; writeln('big ', c);
  readln(t); readln(t); read(t, i); c := ioresult;
  writeln('end ', c, ' ', i);
  close(t);
  {$I+}
  reset(t); readln(t); readln(t); i := 9; read(t, i);
  writeln('checked ', i);
  close(t)
end.
