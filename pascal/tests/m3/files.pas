program files(output);
{ files not named by the program heading are temporary: text written and
  read back, a file of integer and a file of records, the buffer variable
  with get and put, eof on each, a local file in a procedure.
  hand-checked: a text file whose last line has no line end reads as if it
  had one (ISO 7185 6.4.3.5), so after the last character eoln is true and
  eof is not; FPC 3.2.2 says eof }
type rec = record k: integer; name: packed array [1..3] of char end;
var t: text; fi: file of integer; fr: file of rec; i, n, sum: integer;
    c: char; r: rec;

procedure local;
var lf: text; k: integer;
begin
   rewrite(lf);
   writeln(lf, 42:1, ' ', 43:1);
   reset(lf);
   read(lf, k);
   write('local ', k:1);
   read(lf, k);
   writeln(' ', k:1)
end;

begin
   rewrite(t);
   writeln(t, 'hello');
   writeln(t, 17:4, 2.5:6:2);
   write(t, 'x');
   reset(t);
   n := 0;
   while not eoln(t) do begin read(t, c); n := n + 1 end;
   readln(t);
   read(t, i);
   writeln(n:1, ' ', i:1);
   readln(t);
   writeln(t^, ' ', ord(eoln(t)):1);
   get(t);
   writeln(ord(eoln(t)):1, ord(eof(t)):2);
   rewrite(fi);
   for i := 1 to 10 do write(fi, i * i);
   reset(fi);
   sum := 0;
   while not eof(fi) do begin read(fi, i); sum := sum + i end;
   writeln('sum ', sum:1);
   reset(fi);
   writeln('first ', fi^:1);
   get(fi);
   writeln('second ', fi^:1);
   rewrite(fr);
   for i := 1 to 3 do begin
      fr^.k := i * 100;
      fr^.name := 'abc';
      fr^.name[i] := '*';
      put(fr)
   end;
   reset(fr);
   while not eof(fr) do begin
      read(fr, r);
      writeln(r.k:4, ' ', r.name)
   end;
   local
end.
