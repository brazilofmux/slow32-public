program tpfile;
{ Turbo's files: assign, rewrite, append, close, IOResult under $I-,
  erase, rename; typed files with seek, filepos, filesize and writes
  into the middle; untyped files with blockread and blockwrite.  The
  record file's bytes are printed: TP 5.5's and p7's are the same }
type rec = record id: integer; name: string[7] end;
var t: text; s: string; i, n, code: integer; r: rec; db: file of rec;
    u: file; buf: array [1..10] of byte; got: word; l: longint; c: char;
begin
  assign(t, 'OUT.TXT'); rewrite(t);
  writeln(t, 'line one'); writeln(t, 42, ' ', 3.5:0:1); write(t,
      'no end');
  close(t);
  assign(t, 'OUT.TXT'); append(t); writeln(t, '!'); writeln(t,
      'appended'); close(t);
  reset(t); n := 0;
  while not eof(t) do begin readln(t, s); inc(n); writeln(n, ':', s,
      ':', length(s)) end;
  close(t);
  reset(t); readln(t); read(t, i); read(t, c); writeln('i=', i,
      ' c=[', c, ']', eoln(t)); close(t);
  {$I-}
  assign(t, 'NOPE.TXT'); reset(t); writeln('missing: ', IOResult,
      ' ', IOResult);
  close(t); writeln('close unopened: ', IOResult);
  assign(t, 'OUT.TXT'); reset(t); write(t, 'x');
      writeln('write to input: ', IOResult); close(t);
  reset(t); read(t, i); writeln('read word as int: ', IOResult, ' ',
      i); close(t);
  erase(t); writeln('erase: ', IOResult); reset(t);
      writeln('after erase: ', IOResult);
  {$I+}
  assign(db, 'DB.DAT'); rewrite(db);
  for i := 1 to 5 do begin r.id := i * 10; str(i, r.name);
      r.name := 'rec' + r.name; write(db, r) end;
  writeln('size ', filesize(db), ' pos ', filepos(db));
  seek(db, 2); read(db, r); writeln(r.id, ' ', r.name, ' pos ',
      filepos(db));
  seek(db, 1); r.id := 99; r.name := 'changed'; write(db, r);
  seek(db, filesize(db)); r.id := 60; r.name := 'rec6'; write(db, r);
  reset(db); while not eof(db) do begin read(db, r); write(r.id, ' ',
      r.name, '; ') end;
  writeln; writeln('size ', filesize(db), ' ', sizeof(rec)); close(db);
  assign(u, 'DB.DAT'); reset(u, 1); writeln('bytes ', filesize(u));
  blockread(u, buf, 10, got); writeln('got ', got, ' first ', buf[1],
      ' ', buf[3], ' ', buf[4]);
  seek(u, 45); blockread(u, buf, 10, got); writeln('got ', got);
      close(u);
  assign(u, 'BLK.DAT'); rewrite(u, 4);
      for i := 1 to 10 do buf[i] := i * 3;
  blockwrite(u, buf, 2); writeln('blocks ', filesize(u)); close(u);
  rename(u, 'BLK2.DAT'); reset(u, 1); writeln('renamed size ',
      filesize(u)); close(u);
  assign(t, 'BLK2.DAT'); {$I-} reset(t);
      {$I+} writeln('reset renamed: ', IOResult);
  close(t);
  assign(u, 'DB.DAT'); reset(u, 1);
  for i := 1 to filesize(u) do begin blockread(u, buf, 1);
      write(buf[1], ' ') end;
  writeln; close(u);
  writeln('done')
end.
