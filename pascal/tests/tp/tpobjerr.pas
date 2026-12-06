program tpobjerr;
{ hand-checked: a stream that cannot be created reports through
  Error, so StreamError runs.  The directory is not there: 3 }
uses objects;
var s: tdosstream;
procedure onerr(var st: tstream);
begin
   writeln('err ', st.status, ' ', st.errorinfo)
end;
begin
   streamerror := @onerr;
   s.init('no/such/dir/file.dat', stcreate);
   writeln('status ', s.status);
   s.done
end.
