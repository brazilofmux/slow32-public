program tpdispm;
{ dispose's second argument is a destructor; TP 5.5: error 153 }
type
   pa = ^a;
   a = object
      constructor i;
      procedure q; virtual;
   end;
constructor a.i; begin end;
procedure a.q; begin end;
var p: pa;
begin
   new(p, i);
   dispose(p, q)
end.
