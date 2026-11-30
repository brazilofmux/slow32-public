program tppcinl;
{ machine-code bytes for the PC's processor are refused by name }
procedure cli; inline($FA);
begin
   cli
end.
