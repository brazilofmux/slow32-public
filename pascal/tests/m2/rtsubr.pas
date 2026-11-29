program rtsubr(output);
{ hand-checked: assigning a value outside a subrange is an error
  (ISO 6.8.2.2); exit 2 }
var s: 1..10; i: integer;
begin
   for i := 8 to 12 do begin s := i; writeln(s:1) end
end.
