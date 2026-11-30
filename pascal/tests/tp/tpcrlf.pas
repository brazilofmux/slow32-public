program tpcrlf;
{ a text file with DOS line ends, as TP writes them, read line by line
  and character by character: CR LF is one line end }
var t: text; s: string; c: char; n: integer;
begin
   assign(t, 'CRLF.TXT');
   rewrite(t);
   write(t, 'one'#13#10'two words'#13#10#13#10'x'#13'y'#13#10);
   close(t);
   reset(t);
   n := 0;
   while not eof(t) do begin
      readln(t, s);
      n := n + 1;
      writeln(n, ' [', length(s), ']')
   end;
   reset(t);
   n := 0;
   while not eoln(t) do begin
      read(t, c);
      n := n + 1
   end;
   writeln('first line ', n, ' chars');
   close(t)
end.
