unit helper;
interface
var ticks: integer;
procedure tick;
implementation
procedure tick; begin inc(ticks) end;
begin
  ticks := 100; writeln('helper init')
end.
