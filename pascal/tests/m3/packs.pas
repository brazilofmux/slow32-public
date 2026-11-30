program packs(output);
{ pack and unpack between an array of char and a packed one, from an
  offset; and between arrays of integers and packed subranges }
var a: array [1..10] of char; z: packed array [1..4] of char;
   i: integer;
    n: array [0..5] of integer; pz: packed array [1..3] of 0..255;
begin
   for i := 1 to 10 do a[i] := chr(ord('a') + i - 1);
   pack(a, 3, z);
   writeln(z);
   z := 'WXYZ';
   unpack(z, a, 6);
   for i := 1 to 10 do write(a[i]);
   writeln;
   for i := 0 to 5 do n[i] := i * 40;
   pack(n, 2, pz);
   writeln(pz[1]:4, pz[2]:4, pz[3]:4);
   pz[2] := 7;
   unpack(pz, n, 0);
   for i := 0 to 5 do write(n[i]:4);
   writeln
end.
