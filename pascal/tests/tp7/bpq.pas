program bpq;
{ hand-checked: BP 7's $Q+: integer arithmetic overflowing its 16 bits
  is run-time error 215 (TP 7's); $Q- wraps (FPC checks in other widths,
  so it is no oracle here) }
var i, j: integer; l: longint;
begin
   i := 30000;
   j := i + i;
   writeln(j);
   {$Q+}
   l := 100000;
   l := l * 3;
   writeln(l);
   j := i + 2000;
   writeln(j);
   j := i * 2;
   writeln('not reached')
end.
