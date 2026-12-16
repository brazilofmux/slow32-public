program tpobjinit;
{ with $R+, a virtual method of an object no constructor built }
{$R+}
type
   ta = object
      constructor init;
      procedure p; virtual;
   end;
var
   a: ta;

constructor ta.init; begin end;
procedure ta.p; begin writeln('p') end;

begin
   a.init;
   a.p;
   fillchar(a, sizeof(a), 0);
   a.p
end.
