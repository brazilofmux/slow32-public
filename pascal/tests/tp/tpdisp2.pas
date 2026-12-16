program tpdisp2;
{ a block disposed of twice: error 204 }
var p, q: ^integer;
begin
   new(p);
   new(q);
   dispose(p);
   writeln(1);
   dispose(q);
   writeln(2);
   dispose(p);
   writeln(3)
end.
