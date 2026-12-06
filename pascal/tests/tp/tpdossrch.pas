program tpdossrch;
{ hand-checked: the Dos unit's FindFirst, FindNext, GetFAttr, GetFTime
  and FSearch, on files the program makes.  TP under dos-monster is no
  oracle for this: its names are upper case, it lists no . and .. (DOS
  does, in a subdirectory) and its separator is a backslash.  p7 keeps
  the host's names, sorted, and gives a directory size 0, as DOS does }
uses dos;
var s: searchrec; f: text; g: file; a: word; t: longint; dt: datetime;
    k: integer;
procedure mk(n: string; len: integer);
var i: integer;
begin
  assign(f, n); rewrite(f);
  for i := 1 to len do write(f, 'x');
  close(f)
end;
begin
  mkdir('srch');
  mk('srch/alpha.txt', 5);
  mk('srch/beta.pas', 12);
  mk('srch/gamma.txt', 0);
  mk('srch/plain', 3);
  mkdir('srch/sub');
  findfirst('srch/*.*', anyfile, s);
  while doserror = 0 do begin
    writeln(s.name, ' ', s.attr, ' ', s.size);
    findnext(s)
  end;
  writeln('end ', doserror);
  findfirst('srch/*.txt', archive, s);
  while doserror = 0 do begin write(s.name, ' '); findnext(s) end;
  writeln;
  findfirst('srch/?eta.*', archive, s); writeln(s.name, ' ', doserror);
  findfirst('srch/*.*', archive, s);
  k := 0;
  while doserror = 0 do begin k := k + 1; findnext(s) end;
  writeln('files only ', k);
  findfirst('nosuch/*.*', anyfile, s); writeln('nodir ', doserror);
  findfirst('srch/*.zzz', anyfile, s); writeln('none ', doserror);
  findfirst('srch/a*', archive, s); writeln('star ', doserror);
  findfirst('srch/*', archive, s);
  writeln('nostar ', s.name, ' ', doserror);
  assign(g, 'srch/alpha.txt'); getfattr(g, a);
  writeln('attr ', a, ' ', doserror);
  assign(g, 'srch/nope'); getfattr(g, a); writeln('nope ', doserror);
  assign(g, 'srch/beta.pas'); reset(g, 1); getftime(g, t); close(g);
  unpacktime(t, dt); writeln('dated ', dt.year > 1990);
  writeln(fsearch('beta.pas', 'nowhere;srch'));
  writeln(fsearch('alpha.txt', 'srch\'));
  assign(f, 'srch/alpha.txt'); erase(f);
  assign(f, 'srch/beta.pas'); erase(f);
  assign(f, 'srch/gamma.txt'); erase(f);
  assign(f, 'srch/plain'); erase(f);
  rmdir('srch/sub'); rmdir('srch');
  mkdir('back');
  {$I-}
  mkdir('back\sub'); writeln('mksl ', ioresult);
  rmdir('back/sub'); writeln('rmfwd ', ioresult);
  rmdir('back'); writeln('rmback ', ioresult);
  {$I+}
  writeln('clean ', ioresult)
end.
