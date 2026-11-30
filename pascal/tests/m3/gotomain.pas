program gotomain(output);
{ hand-checked: a goto from a procedure into the main program (ISO
  allows it; FPC 3.2.2 refuses it), from two levels down, after which
  the main program's own variables and calls still work }
label 99;
var i: integer;

procedure outer(n: integer);
   procedure inner;
   begin
      if n = 3 then goto 99;
      write(n:2)
   end;
begin
   inner
end;

begin
   for i := 1 to 5 do outer(i);
   writeln('not reached');
99:
   writeln;
   writeln('escaped at ', i:1);
   outer(1);
   writeln
end.
