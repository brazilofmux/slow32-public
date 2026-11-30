program tpcomment;
{ Turbo's two comment kinds are distinct: neither closes the other }
(* a } inside: p} b}de *)
{ and a *) inside { this }
var i: integer; (* { not nested *) 
begin
  i := 1; (* (* not nested either *)
  writeln(i)
end.
