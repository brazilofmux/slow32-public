program tpobj2;
{ Turbo 5.5's objects: Self, a nested routine in a method, objects in
  records and arrays, a list of them through new, with p^ do, string
  results, assignment of a descendant to an ancestor (whose link to
  its table stays its own) }
type
  PNode = ^TNode;
  TNode = object
    val: integer;
    next: PNode;
    constructor Init(v: integer);
    function Describe: string; virtual;
    function Twice: integer;
    procedure Report;
    function Same(var other: TNode): boolean;
  end;
  PLabelled = ^TLabelled;
  TLabelled = object(TNode)
    tag: string[6];
    constructor Init(v: integer; t: string);
    function Describe: string; virtual;
  end;
  TBox = record id: integer; item: TNode end;
constructor TNode.Init(v: integer); begin val := v; next := nil end;
function TNode.Describe: string;
var s: string;
begin str(val, s); Describe := 'node ' + s end;
function TNode.Twice: integer;
  function helper: integer; begin helper := val * 2 end;
begin Twice := helper end;
procedure TNode.Report; begin writeln(Describe, ' twice ', Twice) end;
function TNode.Same(var other: TNode): boolean;
begin Same := (Self.val = other.val) and
      (TypeOf(Self) = TypeOf(other)) end;
constructor TLabelled.Init(v: integer; t: string);
begin TNode.Init(v); tag := t end;
function TLabelled.Describe: string;
begin Describe := TNode.Describe + ' [' + tag + ']' end;
var a: TNode; b: TLabelled; box: TBox; arr: array [1..3] of TNode;
    head, p: PNode; q: PLabelled; i, sum: integer;
begin
  a.Init(5); b.Init(5, 'five'); a.Report; b.Report;
  writeln(a.Same(a), ' ', a.Same(b), ' ', b.Same(b));
  box.id := 1; box.item.Init(42); box.item.Report;
  for i := 1 to 3 do arr[i].Init(i * 11);
  sum := 0; for i := 1 to 3 do sum := sum + arr[i].Twice; writeln(sum);
  head := nil;
  for i := 1 to 4 do begin
    if odd(i) then p := new(PNode, Init(i))
    else begin new(q, Init(i, 'even')); p := q end;
    p^.next := head; head := p
  end;
  p := head; while p <> nil do begin with p^ do Report;
      p := p^.next end;
  a := b; a.Report;
  writeln(a.val, ' ', b.tag)
end.
