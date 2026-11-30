program confspan(output);
{ hand-checked: pack into a conformant array with more elements than the
  unpacked one has from the index on }
var a: array [1..8] of char; z: packed array [1..4] of char; i: integer;
procedure p(var z: packed array [lo..hi: integer] of char; k: integer);
var j: integer;
begin
   pack(a, k, z);
   write('packed from ', k:1, ' ');
   for j := lo to hi do write(z[j]);
   writeln
end;
begin
   for i := 1 to 8 do a[i] := chr(ord('a') + i - 1);
   for i := 4 to 6 do p(z, i)
end.
