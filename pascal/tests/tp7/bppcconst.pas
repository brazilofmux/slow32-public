program bppcconst;
{ typed constants of PChar: one, a table, a record's field; and zero-
  based char arrays shorter than their type }
uses strings;
type
   entry = record key: integer; text: pchar end;
const
   word1 = 'con' + 'st';
   p: pchar = 'hello';
   q: pchar = word1;
   one: pchar = 'x';
   none: pchar = '';
   nul: pchar = nil;
   days: array [1..3] of pchar = ('Mon', 'Tue', 'Wednesday');
   tab: array [0..1] of entry = ((key: 1; text: 'first'),
                                 (key: 2; text: 'second'#33));
   z: array [0..7] of char = 'zed';
var
   i: integer;
procedure local;
const s: pchar = 'kept';
begin
   writeln(s);
   s := 'changed'
end;
begin
   writeln(p, strlen(p), ' ', q, ' ', one, strlen(none), nul = nil);
   for i := 1 to 3 do write(days[i], ' ', strlen(days[i]), ' ');
   writeln;
   for i := 0 to 1 do write(tab[i].key, tab[i].text, ' ');
   writeln(z, strlen(z));
   while p^ <> #0 do begin write(p^, '.'); inc(p) end;
   writeln;
   local;
   local
end.
