unit objects;
{ Turbo Pascal 6's Objects unit, as Borland Pascal 7 has it, for p7
  (docs/plans/swag.md, S4c): TObject, TPoint and TRect, collections
  (plain, sorted, of strings and of PChars), streams on files
  (TDosStream, TBufStream) with Get and Put through RegisterType,
  PString.

  Written for p7 from Borland's documented interface, not from Borland's
  or FPC's code.  Where p7 differs from the PC: a TStreamRec's VmtLink
  is the table's address (TypeOf(T)), not its offset; ForEach, FirstThat
  and LastThat call a procedure local to their caller with the caller's
  frame, as TP does, through a few lines of assembly: SLOW-32's, or
  S/370's (pasc370), chosen by the generator's CPU symbol. }
interface

const
   { TStream's open modes and its errors }
   stcreate = $3C00; stopenread = $3D00; stopenwrite = $3D01;
   stopen = $3D02;
   stok = 0; sterror = -1; stiniterror = -2; streaderror = -3;
   stwriteerror = -4; stgeterror = -5; stputerror = -6;
   { TCollection's }
   maxcollectionsize = 16380;
   coindexerror = -1; cooverflow = -2;

type
   pstring = ^string;
   fnamestr = string[79];
   wordrec = record lo, hi: byte end;
   longrec = record lo, hi: word end;
   pbytearray = ^tbytearray;
   tbytearray = array [0..32767] of byte;
   pwordarray = ^twordarray;
   twordarray = array [0..16383] of word;

   pobject = ^tobject;
   tobject = object
      constructor init;
      procedure free;
      destructor done; virtual;
   end;

   tpoint = object
      x, y: integer;
   end;

   trect = object
      a, b: tpoint;
      procedure assign(xa, ya, xb, yb: integer);
      procedure copy(r: trect);
      procedure move(adx, ady: integer);
      procedure grow(adx, ady: integer);
      procedure intersect(r: trect);
      procedure union(r: trect);
      function contains(p: tpoint): boolean;
      function equals(r: trect): boolean;
      function empty: boolean;
   end;

   pstream = ^tstream;
   pstreamrec = ^tstreamrec;
   tstreamrec = record
      objtype: word;
      vmtlink: pointer;         { TypeOf(T): its table }
      load: pointer;            { @T.Load }
      store: pointer;           { @T.Store }
      next: pstreamrec
   end;

   tstream = object(tobject)
      status, errorinfo: integer;
      constructor init;
      procedure copyfrom(var s: tstream; count: longint);
      procedure error(code, info: integer); virtual;
      procedure flush; virtual;
      function get: pobject;
      function getpos: longint; virtual;
      function getsize: longint; virtual;
      procedure put(p: pobject);
      procedure read(var buf; count: word); virtual;
      function readstr: pstring;
      procedure reset;
      procedure seek(pos: longint); virtual;
      function strread: pchar;
      procedure strwrite(p: pchar);
      procedure truncate; virtual;
      procedure write(var buf; count: word); virtual;
      procedure writestr(p: pstring);
   end;

   pdosstream = ^tdosstream;
   tdosstream = object(tstream)
      handle: word;
      f: file;
      constructor init(filename: fnamestr; mode: word);
      destructor done; virtual;
      function getpos: longint; virtual;
      function getsize: longint; virtual;
      procedure read(var buf; count: word); virtual;
      procedure seek(pos: longint); virtual;
      procedure truncate; virtual;
      procedure write(var buf; count: word); virtual;
   end;

   { the host's files are buffered already: the size is kept, no more }
   pbufstream = ^tbufstream;
   tbufstream = object(tdosstream)
      bufsize: word;
      constructor init(filename: fnamestr; mode, size: word);
   end;

   pitemlist = ^titemlist;
   titemlist = array [0..maxcollectionsize - 1] of pointer;

   pcollection = ^tcollection;
   tcollection = object(tobject)
      items: pitemlist;
      count, limit, delta: integer;
      constructor init(alimit, adelta: integer);
      constructor load(var s: tstream);
      destructor done; virtual;
      function at(index: integer): pointer;
      procedure atdelete(index: integer);
      procedure atfree(index: integer);
      procedure atinsert(index: integer; item: pointer);
      procedure atput(index: integer; item: pointer);
      procedure delete(item: pointer);
      procedure deleteall;
      procedure error(code, info: integer); virtual;
      function firstthat(test: pointer): pointer;
      procedure foreach(action: pointer);
      procedure free(item: pointer);
      procedure freeall;
      procedure freeitem(item: pointer); virtual;
      function getitem(var s: tstream): pointer; virtual;
      function indexof(item: pointer): integer; virtual;
      procedure insert(item: pointer); virtual;
      function lastthat(test: pointer): pointer;
      procedure pack;
      procedure putitem(var s: tstream; item: pointer); virtual;
      procedure setlimit(alimit: integer); virtual;
      procedure store(var s: tstream);
   end;

   psortedcollection = ^tsortedcollection;
   tsortedcollection = object(tcollection)
      duplicates: boolean;
      constructor init(alimit, adelta: integer);
      constructor load(var s: tstream);
      function compare(key1, key2: pointer): integer; virtual;
      function indexof(item: pointer): integer; virtual;
      procedure insert(item: pointer); virtual;
      function keyof(item: pointer): pointer; virtual;
      function search(key: pointer; var index: integer): boolean;
         virtual;
      procedure store(var s: tstream);
   end;

   pstringcollection = ^tstringcollection;
   tstringcollection = object(tsortedcollection)
      function compare(key1, key2: pointer): integer; virtual;
      procedure freeitem(item: pointer); virtual;
      function getitem(var s: tstream): pointer; virtual;
      procedure putitem(var s: tstream; item: pointer); virtual;
   end;

   pstrcollection = ^tstrcollection;
   tstrcollection = object(tsortedcollection)
      function compare(key1, key2: pointer): integer; virtual;
      procedure freeitem(item: pointer); virtual;
      function getitem(var s: tstream): pointer; virtual;
      procedure putitem(var s: tstream; item: pointer); virtual;
   end;

var
   streamerror: pointer;     { a procedure (var s: tstream), or nil }

procedure abstract;
function newstr(const s: string): pstring;
procedure disposestr(p: pstring);
procedure registertype(var s: tstreamrec);

implementation

type
   { a registered type's Load and Store, through their records }
   tloadfn = function(obj: pointer; var s: tstream): boolean;
   tstorefn = procedure(obj: pointer; var s: tstream);
   terrproc = procedure(var s: tstream);

var
   streamtypes: pstreamrec;

procedure abstract;
begin
   runerror(211)
end;

function newstr(const s: string): pstring;
var p: pstring;
begin
   if s = '' then newstr := nil
   else begin
      getmem(p, length(s) + 1);
      p^ := s;
      newstr := p
   end
end;

procedure disposestr(p: pstring);
begin
   if p <> nil then freemem(p, length(p^) + 1)
end;

procedure registertype(var s: tstreamrec);
var r: pstreamrec;
begin
   r := streamtypes;
   while r <> nil do begin
      if r^.objtype = s.objtype then runerror(212);
      r := r^.next
   end;
   s.next := streamtypes;
   streamtypes := @s
end;

{ -------------------------------------------------------- TObject }

{ an object's size, from its table's first word }
function objsize(p: pointer): longint;
type plong = ^longint;
begin
   objsize := plong(p)^
end;

{ every field zero, the table's link (at 0) kept }
constructor tobject.init;
var n: longint;
begin
   n := objsize(typeof(self));
   if n > 4 then fillchar(pbytearray(@self)^[4], n - 4, 0)
end;

procedure tobject.free;
var p: pobject;
begin
   p := @self;
   dispose(p, done)
end;

destructor tobject.done;
begin
end;

{ ---------------------------------------------------------- TRect }

procedure trect.assign(xa, ya, xb, yb: integer);
begin
   a.x := xa; a.y := ya; b.x := xb; b.y := yb
end;

procedure trect.copy(r: trect);
begin
   a := r.a; b := r.b
end;

procedure trect.move(adx, ady: integer);
begin
   a.x := a.x + adx; a.y := a.y + ady;
   b.x := b.x + adx; b.y := b.y + ady
end;

procedure trect.grow(adx, ady: integer);
begin
   a.x := a.x - adx; a.y := a.y - ady;
   b.x := b.x + adx; b.y := b.y + ady;
   if (a.x >= b.x) or (a.y >= b.y) then assign(0, 0, 0, 0)
end;

procedure trect.intersect(r: trect);
begin
   if r.a.x > a.x then a.x := r.a.x;
   if r.a.y > a.y then a.y := r.a.y;
   if r.b.x < b.x then b.x := r.b.x;
   if r.b.y < b.y then b.y := r.b.y;
   if (a.x >= b.x) or (a.y >= b.y) then assign(0, 0, 0, 0)
end;

procedure trect.union(r: trect);
begin
   if r.a.x < a.x then a.x := r.a.x;
   if r.a.y < a.y then a.y := r.a.y;
   if r.b.x > b.x then b.x := r.b.x;
   if r.b.y > b.y then b.y := r.b.y
end;

function trect.contains(p: tpoint): boolean;
begin
   contains := (p.x >= a.x) and (p.x < b.x) and
               (p.y >= a.y) and (p.y < b.y)
end;

function trect.equals(r: trect): boolean;
begin
   equals := (a.x = r.a.x) and (a.y = r.a.y) and
             (b.x = r.b.x) and (b.y = r.b.y)
end;

function trect.empty: boolean;
begin
   empty := (a.x >= b.x) or (a.y >= b.y)
end;

{ -------------------------------------------------------- TStream }

constructor tstream.init;
begin
   tobject.init;
   status := stok;
   errorinfo := 0
end;

procedure tstream.error(code, info: integer);
var e: terrproc;
begin
   status := code;
   errorinfo := info;
   if streamerror <> nil then begin
      @e := streamerror;
      e(self)
   end
end;

procedure tstream.copyfrom(var s: tstream; count: longint);
var buf: array [0..1023] of byte; n: word;
begin
   while (count > 0) and (status = stok) do begin
      if count > sizeof(buf) then n := sizeof(buf) else n := count;
      s.read(buf, n);
      write(buf, n);
      count := count - n
   end
end;

procedure tstream.flush;
begin
end;

procedure tstream.read(var buf; count: word);
begin
   abstract
end;

procedure tstream.write(var buf; count: word);
begin
   abstract
end;

function tstream.getpos: longint;
begin
   abstract
end;

function tstream.getsize: longint;
begin
   abstract
end;

procedure tstream.seek(pos: longint);
begin
   abstract
end;

procedure tstream.truncate;
begin
   abstract
end;

procedure tstream.reset;
begin
   status := stok;
   errorinfo := 0
end;

{ an object, its type's number first, then what its Store wrote }
procedure tstream.put(p: pobject);
var r: pstreamrec; t: pointer; sf: tstorefn; w: word;
begin
   if status <> stok then exit;
   if p = nil then begin
      w := 0;
      write(w, 2);
      exit
   end;
   t := typeof(p^);
   r := streamtypes;
   while (r <> nil) and (r^.vmtlink <> t) do r := r^.next;
   if r = nil then begin
      error(stputerror, 0);
      exit
   end;
   write(r^.objtype, 2);
   @sf := r^.store;
   sf(p, self)
end;

{ an object read back: made, its table set, its Load called }
function tstream.get: pobject;
type plink = ^pointer;
var r: pstreamrec; w: word; p: pointer; lf: tloadfn;
begin
   get := nil;
   if status <> stok then exit;
   read(w, 2);
   if w = 0 then exit;
   r := streamtypes;
   while (r <> nil) and (r^.objtype <> w) do r := r^.next;
   if r = nil then begin
      error(stgeterror, w);
      exit
   end;
   getmem(p, objsize(r^.vmtlink));
   plink(p)^ := r^.vmtlink;
   @lf := r^.load;
   if lf(p, self) then get := p
   else dispose(pobject(p), done)
end;

function tstream.readstr: pstring;
var n: byte; p: pstring;
begin
   readstr := nil;
   read(n, 1);
   if (n > 0) and (status = stok) then begin
      getmem(p, n + 1);
      read(pbytearray(p)^[1], n);
      pbytearray(p)^[0] := n;
      readstr := p
   end
end;

procedure tstream.writestr(p: pstring);
var n: byte;
begin
   if p = nil then begin
      n := 0;
      write(n, 1)
   end else
      write(p^, length(p^) + 1)
end;

function tstream.strread: pchar;
var n: word; p: pchar;
begin
   strread := nil;
   read(n, 2);
   if (n > 0) and (status = stok) then begin
      getmem(p, n + 1);
      read(p^, n);
      p[n] := #0;
      strread := p
   end
end;

procedure tstream.strwrite(p: pchar);
var n: word;
begin
   n := 0;
   if p <> nil then
      while p[n] <> #0 do n := n + 1;
   write(n, 2);
   if n > 0 then write(p^, n)
end;

{ ----------------------------------------------------- TDosStream }

constructor tdosstream.init(filename: fnamestr; mode: word);
var old: byte;
begin
   tstream.init;
   fillchar(f, sizeof(f), 0);
   assign(f, filename);
   old := filemode;
   {$I-}
   case mode of
      stcreate: rewrite(f, 1);
      stopenread: begin filemode := 0; system.reset(f, 1) end;
      stopenwrite: begin filemode := 1; system.reset(f, 1) end;
      stopen: begin filemode := 2; system.reset(f, 1) end
   else
      inoutres := 1
   end;
   {$I+}
   filemode := old;
   errorinfo := ioresult;
   if errorinfo <> 0 then begin
      handle := $FFFF;
      error(stiniterror, errorinfo)
   end else
      handle := 0            { the run-time keeps the host's }
end;

destructor tdosstream.done;
begin
   if handle <> $FFFF then close(f);
   handle := $FFFF;
   tstream.done
end;

function tdosstream.getpos: longint;
begin
   if status <> stok then getpos := -1 else getpos := filepos(f)
end;

function tdosstream.getsize: longint;
begin
   if status <> stok then getsize := -1 else getsize := filesize(f)
end;

procedure tdosstream.read(var buf; count: word);
var got: word;
begin
   if status <> stok then begin
      fillchar(buf, count, 0);
      exit
   end;
   {$I-}
   blockread(f, buf, count, got);
   {$I+}
   if (ioresult <> 0) or (got <> count) then begin
      fillchar(pbytearray(@buf)^[got], count - got, 0);
      error(streaderror, 0)
   end
end;

procedure tdosstream.write(var buf; count: word);
var put: word;
begin
   if status <> stok then exit;
   {$I-}
   blockwrite(f, buf, count, put);
   {$I+}
   if (ioresult <> 0) or (put <> count) then error(stwriteerror, 0)
end;

procedure tdosstream.seek(pos: longint);
begin
   if status <> stok then exit;
   {$I-}
   system.seek(f, pos);
   {$I+}
   if ioresult <> 0 then error(sterror, 0)
end;

procedure tdosstream.truncate;
begin
   if status <> stok then exit;
   {$I-}
   system.truncate(f);
   {$I+}
   if ioresult <> 0 then error(sterror, 0)
end;

constructor tbufstream.init(filename: fnamestr; mode, size: word);
begin
   tdosstream.init(filename, mode);
   bufsize := size
end;

{ ---------------------------------------------------- TCollection }

constructor tcollection.init(alimit, adelta: integer);
begin
   tobject.init;
   items := nil;
   count := 0;
   limit := 0;
   delta := adelta;
   setlimit(alimit)
end;

constructor tcollection.load(var s: tstream);
var c, i: integer;
begin
   tobject.init;
   s.read(c, sizeof(c));
   s.read(limit, sizeof(limit));
   s.read(delta, sizeof(delta));
   items := nil;
   i := limit;
   limit := 0;
   count := 0;
   setlimit(i);
   for i := 0 to c - 1 do atinsert(i, getitem(s))
end;

procedure tcollection.store(var s: tstream);
var i: integer;
begin
   s.write(count, sizeof(count));
   s.write(limit, sizeof(limit));
   s.write(delta, sizeof(delta));
   for i := 0 to count - 1 do putitem(s, items^[i])
end;

destructor tcollection.done;
begin
   freeall;
   setlimit(0)
end;

function tcollection.at(index: integer): pointer;
begin
   if (index < 0) or (index >= count) then begin
      error(coindexerror, index);
      at := nil
   end else
      at := items^[index]
end;

procedure tcollection.atput(index: integer; item: pointer);
begin
   if (index < 0) or (index >= count) then error(coindexerror, index)
   else items^[index] := item
end;

procedure tcollection.atinsert(index: integer; item: pointer);
var i: integer;
begin
   if (index < 0) or (index > count) then begin
      error(coindexerror, index);
      exit
   end;
   if count = limit then begin
      if delta <= 0 then begin
         error(cooverflow, index);
         exit
      end;
      setlimit(limit + delta);
      if count = limit then begin
         error(cooverflow, index);
         exit
      end
   end;
   i := count;
   while i > index do begin
      items^[i] := items^[i - 1];
      i := i - 1
   end;
   items^[index] := item;
   count := count + 1
end;

procedure tcollection.atdelete(index: integer);
var i: integer;
begin
   if (index < 0) or (index >= count) then begin
      error(coindexerror, index);
      exit
   end;
   for i := index to count - 2 do items^[i] := items^[i + 1];
   count := count - 1
end;

procedure tcollection.atfree(index: integer);
var item: pointer;
begin
   item := at(index);
   atdelete(index);
   freeitem(item)
end;

procedure tcollection.delete(item: pointer);
begin
   atdelete(indexof(item))
end;

procedure tcollection.deleteall;
begin
   count := 0
end;

procedure tcollection.free(item: pointer);
begin
   delete(item);
   freeitem(item)
end;

procedure tcollection.freeall;
var i: integer;
begin
   for i := 0 to count - 1 do freeitem(items^[i]);
   count := 0
end;

procedure tcollection.freeitem(item: pointer);
var p: pobject;
begin
   if item <> nil then begin
      p := item;
      dispose(p, done)
   end
end;

{ TP: 212 - code, 213 an index out of range, 214 the collection full }
procedure tcollection.error(code, info: integer);
begin
   runerror(212 - code)
end;

function tcollection.indexof(item: pointer): integer;
var i: integer;
begin
   indexof := -1;
   for i := 0 to count - 1 do
      if items^[i] = item then begin
         indexof := i;
         exit
      end
end;

procedure tcollection.insert(item: pointer);
begin
   atinsert(count, item)
end;

procedure tcollection.pack;
var i, j: integer;
begin
   j := 0;
   for i := 0 to count - 1 do
      if items^[i] <> nil then begin
         items^[j] := items^[i];
         j := j + 1
      end;
   count := j
end;

procedure tcollection.setlimit(alimit: integer);
var p: pitemlist; i: integer;
begin
   if alimit < count then alimit := count;
   if alimit > maxcollectionsize then alimit := maxcollectionsize;
   if alimit <> limit then begin
      if alimit = 0 then p := nil
      else begin
         getmem(p, alimit * sizeof(pointer));
         for i := 0 to count - 1 do p^[i] := items^[i]
      end;
      if limit <> 0 then freemem(items, limit * sizeof(pointer));
      items := p;
      limit := alimit
   end
end;

function tcollection.getitem(var s: tstream): pointer;
begin
   getitem := s.get
end;

procedure tcollection.putitem(var s: tstream; item: pointer);
begin
   s.put(item)
end;

{ the action, a procedure local to ForEach's caller (or global), of
  each item: its static link is the caller's frame, saved in ForEach's
  own (SLOW-32: r30 - 8 to r2, the item in r3; S/370: 3052(10) to R0,
  the item at 0(9), the result in R15).  A while loop, its counters
  in memory, as the call keeps no register }
procedure tcollection.foreach(action: pointer);
var i: integer; it, act: pointer;
begin
   act := action;
   i := 0;
   while i < count do begin
      it := items^[i];
      {$IFDEF CPUSLOW32}
      asm
         ldw r3, it
         ldw r2, r30+-8
         ldw r1, act
         jalr r31, r1, 0
      end;
      {$ENDIF}
      {$IFDEF CPU370}
      asm
         L     1,it
         ST    1,0(9)
         L     0,3052(10)
         L     15,act
         BALR  14,15
      end;
      {$ENDIF}
      i := i + 1
   end
end;

{ the first item test says true of, from the front or the back }
function tcollection.firstthat(test: pointer): pointer;
var i: integer; it, act: pointer; res: longint;
begin
   firstthat := nil;
   act := test;
   i := 0;
   while i < count do begin
      it := items^[i];
      {$IFDEF CPUSLOW32}
      asm
         ldw r3, it
         ldw r2, r30+-8
         ldw r1, act
         jalr r31, r1, 0
         andi r1, r1, 255
         stw res, r1
      end;
      {$ENDIF}
      {$IFDEF CPU370}
      asm
         L     1,it
         ST    1,0(9)
         L     0,3052(10)
         L     15,act
         BALR  14,15
         N     15,=F'255'
         ST    15,res
      end;
      {$ENDIF}
      if res <> 0 then begin
         firstthat := it;
         exit
      end;
      i := i + 1
   end
end;

function tcollection.lastthat(test: pointer): pointer;
var i: integer; it, act: pointer; res: longint;
begin
   lastthat := nil;
   act := test;
   i := count - 1;
   while i >= 0 do begin
      it := items^[i];
      {$IFDEF CPUSLOW32}
      asm
         ldw r3, it
         ldw r2, r30+-8
         ldw r1, act
         jalr r31, r1, 0
         andi r1, r1, 255
         stw res, r1
      end;
      {$ENDIF}
      {$IFDEF CPU370}
      asm
         L     1,it
         ST    1,0(9)
         L     0,3052(10)
         L     15,act
         BALR  14,15
         N     15,=F'255'
         ST    15,res
      end;
      {$ENDIF}
      if res <> 0 then begin
         lastthat := it;
         exit
      end;
      i := i - 1
   end
end;

{ ---------------------------------------------- TSortedCollection }

constructor tsortedcollection.init(alimit, adelta: integer);
begin
   tcollection.init(alimit, adelta);
   duplicates := false
end;

constructor tsortedcollection.load(var s: tstream);
begin
   tcollection.load(s);
   s.read(duplicates, sizeof(duplicates))
end;

procedure tsortedcollection.store(var s: tstream);
begin
   tcollection.store(s);
   s.write(duplicates, sizeof(duplicates))
end;

function tsortedcollection.compare(key1, key2: pointer): integer;
begin
   abstract
end;

function tsortedcollection.keyof(item: pointer): pointer;
begin
   keyof := item
end;

{ binary search for key: true if found, index where it is (the first
  of equals) or where it would go }
function tsortedcollection.search(key: pointer;
                                  var index: integer): boolean;
var lo, hi, mid, c: integer;
begin
   search := false;
   lo := 0;
   hi := count - 1;
   while lo <= hi do begin
      mid := (lo + hi) div 2;
      c := compare(keyof(items^[mid]), key);
      if c < 0 then lo := mid + 1
      else begin
         hi := mid - 1;
         if c = 0 then begin
            search := true;
            if not duplicates then lo := mid
         end
      end
   end;
   index := lo
end;

function tsortedcollection.indexof(item: pointer): integer;
var i: integer;
begin
   indexof := -1;
   if search(keyof(item), i) then begin
      if duplicates then
         while (i < count) and (item <> items^[i]) do i := i + 1;
      if i < count then indexof := i
   end
end;

procedure tsortedcollection.insert(item: pointer);
var i: integer;
begin
   if not search(keyof(item), i) or duplicates then atinsert(i, item)
end;

{ ---------------------------------------------- TStringCollection }

function tstringcollection.compare(key1, key2: pointer): integer;
var a, b: pstring;
begin
   a := key1;
   b := key2;
   if a^ < b^ then compare := -1
   else if a^ > b^ then compare := 1
   else compare := 0
end;

procedure tstringcollection.freeitem(item: pointer);
begin
   disposestr(item)
end;

function tstringcollection.getitem(var s: tstream): pointer;
begin
   getitem := s.readstr
end;

procedure tstringcollection.putitem(var s: tstream; item: pointer);
begin
   s.writestr(item)
end;

{ ------------------------------------------------- TStrCollection }

function tstrcollection.compare(key1, key2: pointer): integer;
var a, b: pchar; n: word;
begin
   a := key1;
   b := key2;
   n := 0;
   while (a[n] = b[n]) and (a[n] <> #0) do n := n + 1;
   compare := ord(a[n]) - ord(b[n])
end;

procedure tstrcollection.freeitem(item: pointer);
var p: pchar; n: word;
begin
   if item <> nil then begin
      p := item;
      n := 0;
      while p[n] <> #0 do n := n + 1;
      freemem(p, n + 1)
   end
end;

function tstrcollection.getitem(var s: tstream): pointer;
begin
   getitem := s.strread
end;

procedure tstrcollection.putitem(var s: tstream; item: pointer);
begin
   s.strwrite(item)
end;

begin
   streamtypes := nil;
   streamerror := nil
end.
