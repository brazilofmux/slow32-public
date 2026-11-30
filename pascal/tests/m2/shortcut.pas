program shortcut(output);
{ and/or evaluate the right operand only when the left does not decide;
  ISO 7185 leaves it open, p7 does as Turbo Pascal and FPC do }
type p = ^integer;
var calls: integer; q: p; b: boolean;

function probe(v: boolean): boolean;
begin
   calls := calls + 1;
   probe := v
end;

begin
   calls := 0;
   b := probe(false) and probe(true);
   b := probe(true) or probe(false);
   b := probe(true) and probe(false) or probe(true);
   writeln(calls:1, ' ', ord(b):1);
   q := nil;
   if (q <> nil) and (q^ > 0) then writeln('no')
   else writeln('nil guarded');
   new(q); q^ := 3;
   if (q = nil) or (q^ > 2) then writeln('three')
end.
