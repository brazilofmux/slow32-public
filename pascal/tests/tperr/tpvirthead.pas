program tpvirthead;
{ a virtual method's heading is the one it overrides }
type
   a = object
      constructor i;
      procedure p(n: integer); virtual;
   end;
   b = object(a)
      procedure p(m: integer); virtual;
   end;
   c = object(b)
      procedure p(m: longint); virtual;
   end;
begin
end.
