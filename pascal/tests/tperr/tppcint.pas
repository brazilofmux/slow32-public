program tppcint;
{ Dos's Intr and Registers are the PC's: refused by name }
uses dos;
var r: registers;
begin
   r.ax := 0;
   intr($10, r)
end.
