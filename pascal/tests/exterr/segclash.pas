{$E+}
segment segclash;
{ an exported name against an external one, alike in 31 characters }
procedure abcdefghijklmnopqrstuvwxyz12345a; external;
procedure abcdefghijklmnopqrstuvwxyz12345b;
begin
end;
.
