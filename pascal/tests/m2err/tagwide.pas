program tagwide(output);
{ a variant tag of type 0..maxint cannot be covered (and its width,
  maxint + 1, must not overflow while p7 counts it) }
type r = record case n: 0..maxint of 1: (c: integer) end;
begin
end.
