program tpctor;
{ Turbo's constructors are boolean functions: Fail gives false; new(p,
  Init) and new(T, Init) give nil when Init fails, the object disposed
  of; a constructor called as a statement drops its result }
type pobj = ^obj;
     obj = object
       v: integer;
       constructor init(n: integer);
       destructor done;
     end;
constructor obj.init(n: integer);
begin
  v := n;
  if n < 0 then fail;
  v := n * 2
end;
destructor obj.done;
begin
end;
var o: obj; p, q: pobj;
begin
  if o.init(3) then writeln('ok ', o.v);
  if not o.init(-1) then writeln('failed ', o.v);
  new(p, init(5)); writeln(p <> nil, ' ', p^.v);
  new(p, init(-5)); writeln(p = nil);
  q := new(pobj, init(7)); writeln(q^.v);
  q := new(pobj, init(-7)); writeln(q = nil);
  o.init(4); writeln(o.v)
end.
