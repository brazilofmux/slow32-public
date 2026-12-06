program tpcond;
{ Turbo's conditional compilation: $DEFINE, $UNDEF, $IFDEF,
  $IFNDEF, $IFOPT, $ELSE, $ENDIF, nested, with braces, quotes and
  directives in the text passed over; VER55 is defined }
{$DEFINE Alpha}
begin
{$IFDEF Alpha} writeln('alpha on'); {$ELSE} writeln('alpha off');
      {$ENDIF}
{$IFDEF Beta} writeln('beta on'); {$ELSE} writeln('beta off'); {$ENDIF}
{$IFNDEF Beta}
  writeln('not beta');
  {$IFDEF Alpha} writeln('nested alpha'); {$ENDIF}
  {$IFDEF Gamma} writeln('no gamma'); {$IFDEF Alpha} x {$ENDIF} {$ENDIF}
{$ELSE}
  writeln('skipped { brace } ''quote''');
  (* {$IFDEF Alpha} in a comment *)
{$ENDIF}
{$UNDEF Alpha}
{$IFDEF Alpha} writeln('still alpha'); {$ELSE} writeln('alpha gone');
      {$ENDIF}
{$IFOPT R-} writeln('range off'); {$ENDIF}
{$R+}
{$IFOPT R+} writeln('range on'); {$ELSE} writeln('wrong'); {$ENDIF}
{$IFDEF VER55} writeln('ver55'); {$ENDIF}
{$IFDEF nosuch}
  writeln('lost
{$ENDIF}
  writeln('kept');
{$IFOPT S+} writeln('stack on'); {$ENDIF}
  writeln('done')
end.
