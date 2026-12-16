program packedin(output);
{ an array that is a field of a packed record is not itself packed, and
  its elements may be variable parameters (ISO 6.6.3.3) }
type
   r = packed record
          a: array [1..3] of integer;
          s: record x: integer end
       end;
var
   v: r;
   b: packed array [1..2] of array [1..2] of integer;
procedure set7(var n: integer);
begin
   n := 7
end;
begin
   set7(v.a[2]);
   set7(v.s.x);
   set7(b[1][2]);
   with v do writeln(a[2]:2, s.x:2, b[1, 2]:2)
end.
