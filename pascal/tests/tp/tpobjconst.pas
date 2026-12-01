program tpobjconst;
{ a typed constant of an object type with virtual methods: its link to
  the table is set, so a virtual call through it works (TP's typed
  constants have it) }
type
  base = object
    n: integer;
    function name: string; virtual;
    function twice: integer;
  end;
  kid = object(base)
    function name: string; virtual;
  end;
function base.name: string; begin name := 'base' end;
function base.twice: integer; begin twice := 2 * n end;
function kid.name: string; begin name := 'kid' end;
const b: base = (n: 3);
      k: kid = (n: 7);
begin
  writeln(b.name, ' ', b.twice, ' ', k.name, ' ', k.twice)
end.
