program filegoto(output);
{ hand-checked: FPC does not set such files up.
  goto out of routines: their files closed, the one of the block the
  label is in still open }
label 9;
var g: text; i: integer; c: char;
procedure a(n: integer);
label 5;
var f: text;
   procedure b;
   var h: text;
   begin rewrite(h); writeln(h, 'zz');
   if odd(n) then goto 5 else goto 9 end;
begin
   rewrite(f); write(f, 'keep'); b;
5: writeln(f, n:2); reset(f); while not eoln(f) do begin read(f, c);
   write(c) end; writeln
end;
begin rewrite(g); writeln(g, 'G'); i := 0;
9: i := i + 1; if i <= 5 then begin a(i); a(i + 1) end;
   reset(g); writeln(g^) end.
