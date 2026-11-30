program tpobjunit;
{ objects declared in a unit (units/objs.pas): a static method
  inherited twice, a virtual one overridden, a constructor }
uses objs;
var cc: C; aa: A;
begin
   cc.Init(5);
   cc.m := 3;
   cc.k := 9;
   cc.Dec;
   cc.Dec;
   cc.Dec;
   cc.Show;
   aa.Init(1);
   aa.Show
end.
