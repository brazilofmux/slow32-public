{$E+}
program fname(output);
{ reset(f, name) and rewrite(f, name), Pascal/VS's binding of a file
  to a name (on SLOW-32, a host file; trailing blanks dropped);
  hand-checked }
type name = packed array [1..12] of char;
var g: text; n: name; c: char;
procedure fill(nm: name; first: char; count: integer);
var f: text; i: integer;
begin
   rewrite(f, nm);
   for i := 0 to count - 1 do write(f, chr(ord(first) + i));
   writeln(f)
end;
procedure show(nm: name);
var f: text;
begin
   reset(f, nm);
   write(nm, ': ');
   while not eoln(f) do begin
      read(f, c);
      write(c)
   end;
   writeln
end;
begin
   fill('p7one.txt   ', 'a', 5);
   fill('p7two.txt   ', 'p', 3);
   show('p7one.txt   ');
   show('p7two.txt   ');
   { a global file, named by a variable, read back, then named again }
   n := 'p7two.txt   ';
   reset(g, n);
   read(g, c);
   writeln('g ', c);
   rewrite(g, 'p7one.txt');
   writeln(g, 'xyz');
   reset(g, 'p7one.txt');
   read(g, c);
   writeln('g ', c);
   show('p7one.txt   ')
end.
