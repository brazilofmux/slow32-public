program tplongdef;
{ a conditional symbol is any length; TP 5.5 compares its first 63
  characters (a name past that cannot be written within column 72) }
{$DEFINE abcdefghijklmnopqrstuvwxyz}
begin
{$IFDEF abcdefghijklmnopqrstuvwxyz} writeln('long'); {$ENDIF}
{$IFDEF abcdefghijklmnopqrstuvwxyX} writeln('wrong'); {$ENDIF}
{$IFDEF abcdefghijklmnopq} writeln('wrong too'); {$ENDIF}
  writeln('done')
end.
