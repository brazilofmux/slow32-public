program rtnil(output);
{ hand-checked: dereferencing nil is an error (ISO 6.5.4); exit 2 }
type p = ^integer;
var q: p;
begin
   new(q); q^ := 7; writeln(q^:1);
   q := nil; writeln(q^:1)
end.
