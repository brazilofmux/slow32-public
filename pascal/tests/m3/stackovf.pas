program stackovf(output);
{ hand-checked: recursion without end is told, not a fault }
procedure down(n: integer);
var
   a: array [1..1000] of integer;
begin
   a[1] := n;
   down(a[1] + 1)
end;
begin
   writeln('going down');
   down(1)
end.
