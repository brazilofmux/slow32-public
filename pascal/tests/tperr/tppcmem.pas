program tppcmem;
{ the PC's memory, Mem[seg:ofs], is refused by name }
begin
   mem[$B800:0] := 65
end.
