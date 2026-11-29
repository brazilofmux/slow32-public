program readio(input, output);
{ reading input: integers, chars and reals across lines; eoln, eof,
  readln; a line counter that needs eoln to see each line end }
var i, j, n, lines, chars: integer; c: char; r, s: real;
begin
   read(i, j);
   readln;
   writeln(i + j:1);
   read(r, s);
   writeln(r * s:10:4);
   readln;
   read(c);
   while c = ' ' do read(c);
   writeln('first non-blank: ', c);
   readln;
   n := 0;
   while not eoln do begin
      read(i);
      n := n + i
   end;
   readln;
   writeln('sum ', n:1);
   lines := 0; chars := 0;
   while not eof do begin
      while not eoln do begin
         read(c);
         chars := chars + 1
      end;
      readln;
      lines := lines + 1
   end;
   writeln(lines:1, ' lines, ', chars:1, ' chars')
end.
