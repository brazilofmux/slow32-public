program tprdonly;
{ hand-checked: DOS's error 5 (TP under dos-monster has 6 for a write
  to a file opened to read, 80 for a rename onto one that is there) }
{$I-}
var
   g, h: file of integer;
   u: file;
   n: integer;
begin
   assign(g, 'RDONLY.DAT');
   rewrite(g); n := 7; write(g, n); close(g);
   filemode := 0;
   reset(g);
   n := 8;
   write(g, n); writeln(ioresult);
   seek(g, 0); read(g, n); writeln(ioresult, ' ', n);
   close(g);
   assign(u, 'RDONLY.DAT');
   reset(u, 1);
   blockwrite(u, n, 1); writeln(ioresult);
   close(u);
   assign(h, 'OTHER.DAT');
   rewrite(h); close(h);
   rename(g, 'OTHER.DAT'); writeln(ioresult);
   erase(g); writeln(ioresult);
   erase(h); writeln(ioresult)
end.
