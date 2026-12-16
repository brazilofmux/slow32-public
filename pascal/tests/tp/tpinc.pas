program tpinc;
{ files included: declarations, a symbol's end, a routine's body, one
  that includes another, one with a uses clause }
{$I tpinca.inc}
const
   here = 1{$I tpincb.inc}2;
   text1 = '{$I tpinca.inc}';
{$IFDEF NOTHERE}
{$I nosuch.inc}
{$ENDIF}
procedure p;
(*$I TPINCC.INC a comment *)
begin
   writeln(a, ' ', b, ' ', here, ' ', text1); p;
   {$R+}
   small := 200;
   small := small + a
end.
