program tpindex;
{ indexing with range checks off (Turbo's default): bounds that are
  negative, characters, enumerations, two dimensions, packed }
type colour = (red, green, blue);
var a: array [-2..2] of integer;
    c: array ['a'..'e'] of integer;
    e: array [colour] of char;
    m: array [1..3, -1..1] of integer;
    p: packed array [5..9] of char;
    i, j, s: integer; ch: char; k: colour;
begin
   for i := -2 to 2 do a[i] := i * 10;
   for ch := 'a' to 'e' do c[ch] := ord(ch) - ord('a');
   e[red] := 'r'; e[green] := 'g'; e[blue] := 'b';
   for i := 1 to 3 do
      for j := -1 to 1 do m[i, j] := i * 10 + j;
   for i := 5 to 9 do p[i] := chr(ord('v') + i - 5);
   s := 0;
   for i := -2 to 2 do s := s + a[i] * (i + 3);
   writeln(s, ' ', a[-2], ' ', a[2]);
   for ch := 'a' to 'e' do write(c[ch]);
   writeln;
   for k := red to blue do write(e[k]);
   writeln;
   for i := 1 to 3 do begin
      for j := -1 to 1 do write(m[i, j]:4);
      writeln
   end;
   for i := 9 downto 5 do write(p[i]);
   writeln(' ', p[5], p[9])
end.
