program fileheap(output);
{ a file inside a record made by new: set up there, closed by dispose }
type r = record k: array[1..20] of integer; f: text end;
     pr = ^r; pd = ^d; d = array [1..100] of integer;
var i, j: integer; p: pr; q: pd; c: char;
begin
   for i := 1 to 30 do begin
      new(q); for j := 1 to 100 do q^[j] := 77777; dispose(q);
      new(p); rewrite(p^.f); writeln(p^.f, i:1); reset(p^.f);
   read(p^.f, c); write(c); dispose(p)
   end; writeln
end.
