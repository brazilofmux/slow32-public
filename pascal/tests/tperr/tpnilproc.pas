program tpnilproc;
{ TP 5.5 has no procedural nil but @f := nil; its error 20 }
type pr = procedure;
var p: pr;
begin
   p := nil
end.
