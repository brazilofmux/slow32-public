unit printer;
{ Turbo Pascal's Printer unit: Lst, the list device.  No printer is
  under SLOW-32; what is written to Lst goes to a file named PRN in the
  current directory, as DOS calls the device, to be printed from
  there. }
interface
var
   lst: text;
implementation
begin
   assign(lst, 'PRN');
   rewrite(lst)
end.
