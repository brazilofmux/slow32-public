program newtagfile(output);
{ new(p, tag) and dispose(p, tag) of a record with a file in it: the
  record's size, not the tag's }
type
   r = record
          f: text;
          case b: boolean of
             true: (a: array [1..50] of integer);
             false: ()
       end;
var
   p, q: ^r;
   i, n: integer;
begin
   for n := 1 to 30 do begin
      new(p, true);
      new(q, true);
      for i := 1 to 50 do p^.a[i] := i;
      rewrite(q^.f);
      for i := 1 to 50 do q^.a[i] := -i;
      writeln(q^.f, 'x');
      reset(q^.f);
      write(q^.f^, p^.a[50]:3);
      dispose(p, true);
      dispose(q, true)
   end;
   writeln
end.
