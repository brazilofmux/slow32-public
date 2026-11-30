{$E+}
program segcall(output);
{ calls into the segment segcall.seg; hand-checked }
type vec = array [1..3] of integer;
var count, v: integer; a: vec;
function twice(x: integer): integer; external;
procedure bump(var v: integer; by: integer); external;
procedure show(s: integer); external;
function hyp(a, b: real): real; external;
procedure total(var a: vec; var s: integer); external;
procedure apply(function f(x: integer): integer; n: integer);
   external;
procedure inner;
var loc: integer;
   function addloc(x: integer): integer;
   begin
      addloc := x + loc
   end;
begin
   loc := 100;
   apply(addloc, 5);
   apply(twice, 7);
   writeln('inner ', twice(loc):1)
end;
begin
   count := 1000;
   v := 1;
   bump(v, 5);
   writeln('bumped ', v:1, ' twice ', twice(v):1);
   a[1] := 4; a[2] := 5; a[3] := 6;
   total(a, v);
   writeln('total ', v:1);
   writeln('hyp ', hyp(3.0, 4.0):4:1);
   inner;
   show(0);
   writeln('own count ', count:1)
end.
