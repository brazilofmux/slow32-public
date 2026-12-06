program tpprocpar;
{ hand-checked: TP 5.5 refuses a type written in a parameter list
  (error 12), which p7 takes.  The names that type enters must not
  move the later parameter's frame slot (they gave -14716), and the
  local file is still opened }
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
