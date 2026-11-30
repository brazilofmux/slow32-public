program pointers(output);
{ pointers: new, dispose, nil, a linked list and a binary tree, a
  pointer type naming its record before the record is declared }
type link = ^node;
     node = record val: integer; next: link end;
     tree = ^tnode;
     tnode = record key: integer; left, right: tree end;
var head, p, q: link; i, sum: integer; root: tree;

procedure insert(var t: tree; k: integer);
begin
   if t = nil then begin
      new(t);
      t^.key := k; t^.left := nil; t^.right := nil
   end else if k < t^.key then insert(t^.left, k)
   else insert(t^.right, k)
end;

procedure walk(t: tree);
begin
   if t <> nil then begin
      walk(t^.left);
      write(t^.key:3);
      walk(t^.right)
   end
end;

function depth(t: tree): integer;
var a, b: integer;
begin
   if t = nil then depth := 0
   else begin
      a := depth(t^.left); b := depth(t^.right);
      if a > b then depth := a + 1 else depth := b + 1
   end
end;

begin
   head := nil;
   for i := 1 to 10 do begin
      new(p);
      p^.val := i * i;
      p^.next := head;
      head := p
   end;
   sum := 0;
   p := head;
   while p <> nil do begin
      sum := sum + p^.val;
      q := p;
      p := p^.next;
      dispose(q)
   end;
   writeln(sum:1);
   root := nil;
   insert(root, 50); insert(root, 30); insert(root, 70);
   insert(root, 20); insert(root, 40); insert(root, 60);
   insert(root, 80); insert(root, 35);
   walk(root);
   writeln;
   writeln(depth(root):1);
   with root^ do
      writeln(key:1, ' ', left^.key:1, ' ', right^.right^.key:1)
end.
