unit base;
interface
type colour = (red, green, blue);
     name = string[12];
const greeting: name = 'hello';
      limit = 10;
var calls: integer;
function shout(s: name): name;
function which: name;
implementation
function shout(s: name): name;
var i: integer; r: name;
begin
  inc(calls); r := s;
  for i := 1 to length(r) do r[i] := upcase(r[i]);
  shout := r
end;
function which: name; begin which := 'base' end;
begin
  calls := 0; writeln('base init')
end.
