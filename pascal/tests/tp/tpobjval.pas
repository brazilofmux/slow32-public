program tpobjval;
{ a descendant passed by value is the ancestor; a constructor called
  in a with; a field list with no last semicolon }
type
   ta = object
      x: integer;
      constructor init(i: integer);
      procedure p; virtual;
      procedure run;
   end;
   tb = object(ta)
      y: integer;
      constructor init(i: integer);
      procedure p; virtual;
   end;
   tc = object u: integer; w: char end;
   td = object(tc) z: integer end;
   te = object end;
var
   a: ta;
   b: tb;
   s: array [1..2] of tb;
   r: record o: ta end;
   d: td;

constructor ta.init(i: integer); begin x := i end;
procedure ta.p; begin writeln('a ', x) end;
procedure ta.run; begin p end;
constructor tb.init(i: integer); begin ta.init(i); y := 2 * i end;
procedure tb.p; begin writeln('b ', x, ' ', y) end;

procedure byval(o: ta);
begin
   o.p; o.run; o.x := 99; o.run
end;

procedure byvar(var o: ta);
begin
   o.run
end;

begin
   b.init(3);
   byval(b);
   byvar(b);
   with s[2] do begin
      init(4);
      run
   end;
   s[2].run;
   with r, o do init(5);
   r.o.run;
   a.init(1);
   a := b;
   a.run;
   d.u := 1; d.z := 2;
   writeln(d.u + d.z, ' ', sizeof(te))
end.
