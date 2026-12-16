program tpioerr;
{ the error each misuse of a file gives }
{$I-}
var
   f: text;
   g: file of integer;
   s: string;
   n: integer;
begin
   writeln(f, 'x'); writeln(ioresult);
   readln(f, s); writeln(ioresult);
   close(f); writeln(ioresult);
   writeln(eof(f)); writeln(ioresult);
   writeln(eof(g)); writeln(ioresult);
   assign(f, 'NONE.TXT');
   append(f); writeln(ioresult);
   erase(f); writeln(ioresult);
   rename(f, 'OTHER'); writeln(ioresult);
   flush(f); writeln(ioresult);
   rewrite(f);
   writeln(eof(f)); writeln(ioresult);
   close(f);
   reset(f); flush(f); writeln(ioresult);
   writeln(f, 'x'); writeln(ioresult);
   close(f);
   erase(f); writeln(ioresult);
   mkdir('SUBD');
   assign(f, 'SUBD'); reset(f); writeln(ioresult);
   rmdir('SUBD'); writeln(ioresult);
   assign(g, 'NONE.DAT');
   rewrite(g); n := 1; write(g, n, n);
   seek(g, -1); writeln(ioresult, filepos(g));
   close(g);
   erase(g); writeln(ioresult)
end.
