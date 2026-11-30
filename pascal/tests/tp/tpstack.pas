program tpstack;
{ $S+, Turbo's default: endless recursion is run-time error 202, stack
  overflow, not a fault }
var n: longint;
procedure r(k: longint);
var pad: array [1..100] of integer;
begin
  n := n + 1;
  pad[1] := k;
  r(k + 1)
end;
begin
  n := 0;
  r(0)
end.
