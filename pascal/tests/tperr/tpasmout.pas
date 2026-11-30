program tpasmout;
{ an asm block reaches its own routine's variables and static ones,
  not an enclosing routine's }
procedure outer;
var x: longint;
   procedure inner;
   begin
      asm
         ldw r1, x
      end
   end;
begin
end;
begin
end.
