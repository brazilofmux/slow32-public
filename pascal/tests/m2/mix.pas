program mix(output);
{ interactions: with registers live across calls, set temporaries in
  arguments and conditions, outer-frame arrays from nested procedures,
  global records, sorting records, a queue of pointers }
const n = 12;
type item = record key: integer; tag: char; seen: boolean end;
     table = array [1..n] of item;
     cset = set of char;
     qp = ^qnode;
     qnode = record v: integer; next: qp end;
var t: table; g: item; i: integer; qhead, qtail: qp;

function count(s: cset; lo, hi: char): integer;
var c: char; k: integer;
begin
   k := 0;
   for c := lo to hi do if c in s then k := k + 1;
   count := k
end;

function twice(x: integer): integer;
begin
   twice := 2 * x
end;

procedure sort(var a: table);
var i, j: integer; tmp: item;
begin
   for i := 2 to n do begin
      tmp := a[i];
      j := i - 1;
      while (j >= 1) and (a[j].key > tmp.key) do begin
         a[j + 1] := a[j];
         j := j - 1
      end;
      a[j + 1] := tmp
   end
end;

procedure outer;
var local: array [1..5] of integer; k: integer;
   procedure inner(m: integer);
   var j: integer;
   begin
      for j := 1 to 5 do local[j] := local[j] + m * j
   end;
   function total: integer;
   var j, s: integer;
   begin
      s := 0;
      for j := 1 to 5 do s := s + local[j];
      total := s
   end;
begin
   for k := 1 to 5 do local[k] := 0;
   inner(1); inner(10);
   writeln('outer total ', total:1, ' ', local[5]:1)
end;

procedure enqueue(v: integer);
var p: qp;
begin
   new(p); p^.v := v; p^.next := nil;
   if qhead = nil then qhead := p else qtail^.next := p;
   qtail := p
end;

function dequeue: integer;
var p: qp;
begin
   p := qhead;
   dequeue := p^.v;
   qhead := p^.next;
   dispose(p)
end;

begin
   for i := 1 to n do
      with t[i] do begin
         key := (i * 37) mod 17 - 8;
         tag := chr(ord('a') + twice(i) mod 26);
         seen := key + 8 in [6..10]
      end;
   sort(t);
   for i := 1 to n do
      with t[i] do write(key:3, tag, ord(seen):1);
   writeln;
   writeln(count(['a'..'f', 'x'], 'a', 'z'):1, ' ',
           count(['a'..'z'] - ['m'..'p'], 'k', 'r'):1, ' ',
           count([t[1].tag, t[2].tag], 'a', 'z') +
              twice(count(['q'], 'p', 'r')):1);
   g.key := 5; g.tag := 'g'; g.seen := false;
   with g do begin
      key := key + twice(key);
      seen := tag in ['a'..'h']
   end;
   writeln(g.key:1, ' ', g.tag, ' ', ord(g.seen):1);
   if (['a', 'b'] <= ['a'..'c']) and not ('z' in ['a'..'c']) then
      writeln('set conditions');
   outer;
   qhead := nil;
   for i := 1 to 5 do enqueue(i * i);
   while qhead <> nil do write(dequeue:4);
   writeln
end.
