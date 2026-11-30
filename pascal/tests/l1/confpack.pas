program confpack(output);
{ hand-checked: FPC 3.2.2 has no conformant arrays }
type str = packed array [1..6] of char;
     buf = array [1..10] of char;
     ints = array [0..7] of integer;
var s: str; b: buf; i: integer; v: ints;

procedure packin(var a: array [lo..hi: integer] of char; k: integer;
                 var z: packed array [zl..zh: integer] of char);
begin
   pack(a, k, z)
end;

procedure unpackto(var z: packed array [zl..zh: integer] of char;
                   var a: array [lo..hi: integer] of char; k: integer);
begin
   unpack(z, a, k)
end;

procedure fixedz(var a: array [lo..hi: integer] of char; k: integer);
begin
   pack(a, k, s)
end;

procedure fixeda(var z: packed array [zl..zh: integer] of char);
begin
   unpack(z, b, 5)
end;

{ a label in a routine with a value conformant array: the stack pointer
  is set from the frame word, and a goto from a nested routine lands
  there }
procedure jumps(c: array [lo..hi: integer] of integer; n: integer);
label 1, 2;
var k, t: integer;
   procedure deep(m: integer);
   var pad: array [1..50] of integer; j: integer;
   begin
      for j := 1 to 50 do pad[j] := -m;
      if m = 0 then goto 2;
      deep(m - 1)
   end;
   function burn(m: integer): integer;
   var pad: array [1..100] of integer; j: integer;
   begin
      for j := 1 to 100 do pad[j] := 999;
      if m = 0 then burn := pad[100] - 999
      else burn := burn(m - 1) + pad[1] - 999
   end;
begin
   t := 0;
   k := lo;
1: c[k] := c[k] * 2;
   t := t + c[k];
   k := k + 1;
   if k <= hi then goto 1;
   deep(n);
   writeln('not reached');
2: t := t + burn(20);
   for k := lo to hi do write(c[k]:4);
   writeln(' t=', t:1)
end;

begin
   for i := 1 to 10 do b[i] := chr(ord('a') + i - 1);
   packin(b, 3, s);
   writeln(s);
   s := 'UVWXYZ';
   unpackto(s, b, 2);
   for i := 1 to 10 do write(b[i]);
   writeln;
   for i := 1 to 10 do b[i] := chr(ord('k') + i - 1);
   fixedz(b, 5);
   writeln(s);
   s := '123456';
   fixeda(s);
   for i := 1 to 10 do write(b[i]);
   writeln;
   for i := 0 to 7 do v[i] := i;
   jumps(v, 5);
   jumps(v, 0);
   for i := 0 to 7 do write(v[i]:2);
   writeln
end.
