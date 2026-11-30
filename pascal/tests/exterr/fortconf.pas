{$E+}
program fortconf(output);
{ fortran linkage passes addresses: no conformant arrays }
procedure f(var a: array [lo..hi: integer] of real); fortran;
begin
end.
