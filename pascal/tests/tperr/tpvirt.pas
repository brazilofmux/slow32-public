program tpvirt;
{ an override of a virtual method is virtual too; TP 5.5: error 149 }
type
   A = object
      procedure P; virtual;
   end;
   B = object(A)
      procedure P;
   end;
procedure A.P;
begin
end;
procedure B.P;
begin
end;
begin
end.
