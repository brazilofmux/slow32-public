program tplocal;
{ a nested routine has no address for a procedural variable; TP 5.5:
  error 143 }
type pr = procedure;
var p: pr;
procedure outer;
   procedure inner;
   begin
   end;
begin
   p := inner
end;
begin
end.
