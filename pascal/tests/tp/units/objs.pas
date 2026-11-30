unit objs;
{ objects in a unit's interface: their methods and table exported }
interface
type
  A = object
    v: integer;
    constructor Init(x: integer);
    procedure Show; virtual;
    procedure Dec;
  end;
  B = object(A)
    m: integer;
    procedure Dec;
  end;
  C = object(B)
    k: integer;
    procedure Show; virtual;
  end;
implementation
constructor A.Init(x: integer); begin v := x end;
procedure A.Show; begin writeln('A ', v) end;
procedure A.Dec; begin v := v - 1 end;
procedure B.Dec; begin if v > m then A.Dec end;
procedure C.Show; begin writeln('C ', v, ' ', k) end;
end.
