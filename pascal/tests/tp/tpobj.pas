program tpobj;
{ Turbo 5.5's objects: inheritance, virtual methods through ancestor
  pointers, constructors and virtual destructors, new and dispose with
  them, new as a function, TypeOf, an ancestor's method called by its
  type's name, a descendant for an ancestor var parameter, with }
type
  PShape = ^TShape;
  TShape = object
    x, y: integer;
    constructor Init(ax, ay: integer);
    function Area: real; virtual;
    function Name: string; virtual;
    procedure Show;
    procedure MoveBy(dx, dy: integer);
    destructor Done; virtual;
  end;
  PCircle = ^TCircle;
  TCircle = object(TShape)
    r: integer;
    constructor Init(ax, ay, ar: integer);
    function Area: real; virtual;
    function Name: string; virtual;
    destructor Done; virtual;
  end;
  TSquare = object(TShape)
    side: integer;
    constructor Init(ax, ay, s: integer);
    function Area: real; virtual;
  end;
var count: integer;
constructor TShape.Init(ax, ay: integer); begin x := ax; y := ay;
      inc(count) end;
function TShape.Area: real; begin Area := 0 end;
function TShape.Name: string; begin Name := 'shape' end;
procedure TShape.Show;
begin writeln(Name, ' at ', x, ',', y, ' area ', Area:0:2) end;
procedure TShape.MoveBy(dx, dy: integer); begin x := x + dx;
      y := y + dy end;
destructor TShape.Done; begin dec(count) end;
constructor TCircle.Init(ax, ay, ar: integer);
begin TShape.Init(ax, ay); r := ar end;
function TCircle.Area: real; begin Area := pi * r * r end;
function TCircle.Name: string;
      begin Name := 'circle r' + chr(48 + r) end;
destructor TCircle.Done; begin writeln('circle done'); TShape.Done end;
constructor TSquare.Init(ax, ay, s: integer);
begin TShape.Init(ax, ay); side := s end;
function TSquare.Area: real; begin Area := side * side end;
procedure Grow(var s: TShape); begin s.MoveBy(10, 10) end;
var s: TShape; c: TCircle; q: TSquare; list: array [1..3] of PShape;
      i: integer;
    p: PShape;
begin
  s.Init(1, 2); c.Init(3, 4, 2); q.Init(5, 6, 3);
  s.Show; c.Show; q.Show;
  Grow(c); c.Show;
  list[1] := @s; list[2] := @c; list[3] := @q;
  for i := 1 to 3 do list[i]^.Show;
  p := new(PCircle, Init(7, 8, 1)); p^.Show;
  writeln(count, ' ', TypeOf(p^) = TypeOf(TCircle), ' ',
      TypeOf(c) = TypeOf(TShape));
  dispose(p, Done); writeln(count);
  new(p, Init(9, 9)); p^.Show; dispose(p, Done);
  with c do begin MoveBy(1, 1); Show; writeln(r) end
end.
