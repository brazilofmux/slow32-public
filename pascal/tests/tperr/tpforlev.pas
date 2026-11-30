program tpforlev;
{ an enclosing routine's variable is no control variable, in TP too }
procedure outer;
var oi: integer;
   procedure inner;
   begin
      for oi := 1 to 2 do write(oi)
   end;
begin
   inner
end;
begin
   outer
end.
