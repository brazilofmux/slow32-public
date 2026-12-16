program tpobjnew;
{ new(p, Init(...)): p is given the object once it is built }
type
   pn = ^n;
   n = object
      next: pn;
      v: integer;
      constructor init(w: integer; nx: pn);
      destructor done; virtual;
   end;
var
   h: pn;
   a: array [1..3] of pn;
   r: record p: pn end;
   q: ^pn;
   i, count: integer;

constructor n.init(w: integer; nx: pn);
begin
   if w = 0 then fail;
   count := count + 1;
   v := w;
   next := nx
end;

destructor n.done;
begin
   if next <> nil then dispose(next, done);
   write(v, ' ')
end;

procedure byvar(var p: pn);
begin
   new(p, init(0, p));
   writeln(p = nil);
   new(p, init(4, p));
   writeln(p^.next = nil)
end;

begin
   h := nil;
   count := 0;
   for i := 1 to 4 do new(h, init(i, h));
   dispose(h, done);
   writeln;
   i := 2;
   new(a[i], init(5, nil));
   writeln(count, ' ', a[2]^.v);
   new(a[i], init(0, nil));
   writeln(a[2] = nil);
   new(q);
   q^ := a[2];
   new(q^, init(6, q^));
   writeln(q^^.v, ' ', q^^.next = nil);
   with r do begin
      new(p, init(0, nil));
      writeln(p = nil)
   end;
   byvar(h)
end.
