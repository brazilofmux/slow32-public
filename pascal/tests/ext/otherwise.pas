(*$X+,E+*)
program otherwise(output);
{ case with otherwise (Pascal/VS), taken under $E+; hand-checked }
label 1;
var i, n: integer;
begin
   for i := 0 to 6 do
      case i of
         1, 3: write('odd ');
         2: write('two ')
         otherwise write('other'); write(i:1); write(' ')
      end;
   writeln;
   case 'q' of
      'a': writeln('a');
      otherwise writeln('not a');
   end;
   { only otherwise, and one nested in another's otherwise }
   for i := 1 to 2 do
      case i of
         otherwise
            case i * 10 of
               10: writeln('ten')
               otherwise writeln('not ten: ', i * 10:1)
            end
      end;
   { a label in the otherwise statements, a goto among them }
   n := 0;
   case 9 of
      1: writeln('one');
      otherwise
         1: n := n + 1;
         if n < 3 then goto 1;
         writeln('looped ', n:1)
   end;
   { no match without otherwise is still an error: not reached here }
   case n of 3: writeln('three') end
end.
