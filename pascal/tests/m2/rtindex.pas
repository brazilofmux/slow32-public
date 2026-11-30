program rtindex(output);
{ hand-checked: an index out of range is an error (ISO 6.5.3.2);
  exit 2 }
var a: array [1..3] of integer; i: integer;
begin
   for i := 1 to 4 do begin a[i] := i; writeln(a[i]:1) end
end.
