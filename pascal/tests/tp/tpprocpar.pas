program tpprocpar;
{ a procedural type between two parameters must not take the later
  parameter's frame slot; the local file is still opened }
procedure dummy;
begin
end;
procedure q(a: procedure; b: integer);
var f: text; k: integer;
begin
   assign(f, 'pp.txt');
   rewrite(f);
   writeln(f, b);
   close(f);
   reset(f);
   readln(f, k);
   close(f);
   writeln(k)
end;
begin
   q(dummy, 7)
end.
