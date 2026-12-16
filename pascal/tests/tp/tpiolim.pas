program tpiolim;
{ I/O checking off: a real past range, a number read at end of file
  (0, no error), and blockread of a file not opened }
var t: text; i, c: integer; r: real; u: file;
    buf: array [1..4] of byte; got: word;
begin
   assign(t, 'n.txt');
   rewrite(t);
   writeln(t, '1e9999');
   writeln(t, '5');
   close(t);
   {$I-}
   reset(t);
   read(t, r);
   c := ioresult;
   writeln('big ', c);
   readln(t);
   readln(t);
   read(t, i);
   c := ioresult;
   writeln('end ', c, ' ', i);
   close(t);
   assign(u, 'n.txt');
   blockread(u, buf, 1, got);
   c := ioresult;
   writeln('blk ', c, ' ', got);
   {$I+}
end.
