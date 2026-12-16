program tptextin;
{ text read as TP 5.5 reads it: its line ends, its end, its numbers }
{$I-}
var
   f: text;
   s: string;
   c: char;
   i, j: integer;
   l: longint;
   r: real;

procedure make(t: string);
begin
   assign(f, 'TIN.TXT');
   rewrite(f);
   write(f, t);
   close(f);
   reset(f)
end;

procedure chars;
begin
   while not eof(f) do begin
      if eoln(f) then write('/');
      read(f, c);
      write(ord(c), ' ')
   end;
   writeln(eoln(f))
end;

begin
   make('a'#13#10'b'#13#10#13#10);
   chars;
   make('a'#13#10'b');
   chars;
   make('a'#13'b'#26'cd');
   chars;
   make('ab'#13#10'cd');
   read(f, c, c, c);
   readln(f, s);
   writeln(length(s), ord(s[1]), eof(f));
   make(#9'5'#9'6  '#13#10#9#9'7');
   read(f, i, j, l);
   writeln(i, j, l, eof(f));
   make('5,6 7x 8');
   for i := 1 to 4 do begin
      read(f, j);
      l := ioresult;
      writeln(j, ' ', l)
   end;
   make('99999999999 $FFFF 32768 -32769 +4 3.5 $ 8 -$10');
   for i := 1 to 9 do begin
      l := -1;
      read(f, l);
      j := ioresult;
      if j = 0 then writeln(l) else writeln('error ', j)
   end;
   make('- 5 +3 1. .5 1e 2e1x 9 -1.5E+2');
   for i := 1 to 9 do begin
      read(f, r);
      j := ioresult;
      if j = 0 then writeln(r:8:2) else writeln('error ', j)
   end;
   make('  4  '#13#10#13#10' 5 '#13#10'  ');
   l := 0;
   while not seekeof(f) do begin
      read(f, i);
      l := l + i
   end;
   writeln(l, eof(f));
   reset(f);
   while not eof(f) do begin
      while not seekeoln(f) do begin
         read(f, c);
         write(c)
      end;
      readln(f);
      write('/')
   end;
   writeln;
   append(f);
   write(f, 'x', #26, 'yy');
   close(f);
   append(f);
   write(f, 'z');
   close(f);
   reset(f);
   readln(f);
   readln(f);
   readln(f, s);
   writeln('[', s, ']', eof(f));
   close(f);
   erase(f)
end.
