
{ ------------------------------------------------------------- errors }

procedure message(n: integer);
begin
   case n of
    1: write(output, 'unexpected end of file');
    2: write(output, 'identifier expected');
    3: write(output, 'integer too large');
    4: write(output, 'string not closed on its line');
    5: write(output, 'comment not closed');
    6: write(output, 'character not allowed here');
    7: write(output, 'identifier too long');
    8: write(output, 'string too long');
    9: write(output, 'too many identifiers');
   10: write(output, 'identifier declared twice in this block');
   11: write(output, 'identifier not declared');
   12: write(output, '";" expected');
   13: write(output, '"." expected');
   14: write(output, '":" expected');
   15: write(output, '":=" expected');
   16: write(output, '"(" expected');
   17: write(output, '")" expected');
   18: write(output, '"=" expected');
   19: write(output, '"then" expected');
   20: write(output, '"do" expected');
   21: write(output, '"to" or "downto" expected');
   22: write(output, '"of" expected');
   23: write(output, '"end" expected');
   24: write(output, '"until" expected');
   25: write(output, '"begin" expected');
   26: write(output, '"program" expected');
   27: write(output, 'type identifier expected');
   28: write(output, 'constant expected');
   29: write(output, 'types do not match');
   30: write(output, 'integer expression expected');
   31: write(output, 'boolean expression expected');
   32: write(output, 'not implemented yet');
   33: write(output, 'expression expected');
   34: write(output, 'variable expected');
   35: write(output, 'wrong number of parameters');
   36: write(output, 'a variable parameter takes a variable');
   37: write(output, 'expression too complex');
   38: write(output, 'label not declared');
   39: write(output, 'label defined twice');
   40: write(output, 'label declared but not defined');
   41: write(output, 'label must be 0 to 9999');
   42: write(output, 'too many labels');
   43: write(output, 'ordinal expression expected');
   44: write(output, 'division by zero');
   45: write(output, 'overflow in a constant expression');
   46: write(output, 'not a procedure');
   47: write(output, 'forward procedure has no body');
   48: write(output, 'blocks nested too deeply');
   49: write(output, 'too many types');
   50: write(output, 'too many parameters or units');
   51: write(output, 'too many characters in names and constants');
   52: write(output, 'control variable must be local to the block');
   53: write(output, 'value out of range');
   54: write(output, 'cannot be assigned to');
   55: write(output, 'parameter list repeated for a forward procedure');
   56: write(output, '"," or ")" expected');
   57: write(output, 'case constant repeated');
   58: write(output, 'not a function');
   59: write(output, 'label must be in this block');
   60: write(output, 'statement expected');
   61: write(output, 'ordinal type expected');
   62: write(output, 'index or base type too large');
   63: write(output, 'set elements must lie in 0..255');
   64: write(output, 'lower bound greater than upper bound');
   65: write(output, 'no such field');
   66: write(output, 'record expected');
   67: write(output, 'array expected');
   68: write(output, 'pointer expected');
   69: write(output, 'field declared twice');
   70: write(output, 'type too large');
   71: write(output, 'with statements nested too deeply');
   72: write(output, 'too many record fields');
   73: write(output,
             'too many pointer types naming types not yet declared');
   74: write(output, 'an element of a packed structure ',
             'cannot be a variable parameter');
   75: write(output, 'set expected');
   76: write(output, 'operator not allowed on this type');
   77: write(output, '"]" expected');
   78: write(output, '".." expected');
   79: write(output, 'a function returns a simple type or a pointer');
   80: write(output, 'digit expected');
   81: write(output, 'too many real constants');
   82: write(output, 'file expected');
   83: write(output, 'a text file expected');
   84: write(output, 'a file is passed as a variable parameter only');
   85: write(output,
             'procedure or function not congruent with the parameter');
   86: write(output, 'too many parameters in one list');
   87: write(output, 'packed array expected');
   88: write(output, 'unpacked array expected');
   89: write(output, 'a string has at least one character');
   90: write(output, 'identifier used in its own definition');
   91: write(output,
             'the control variable of a for statement is threatened');
   92: write(output,
             'the tag constants must cover the tag type, once each');
   93: write(output, 'a number runs into what follows it');
   94: write(output, 'identifier used here before its declaration ',
             'in this block');
   95: write(output, 'program parameter repeated');
   96: write(output, 'the function result is never assigned');
   97: write(output, 'goto into a statement that does not contain it');
   98: write(output, 'a file cannot be part of a file');
   99: write(output,
             'internal error: a statement left registers in use');
  100: write(output,
             'not conformable with the conformant array schema');
  101: write(output,
             'the arrays of one conformant array specification ',
             'must have one type');
  102: write(output, 'a conformant array is passed whole only ',
             'to a variable parameter');
  103: write(output, 'routine too large for the code generator');
  104: write(output, 'external or fortran only at the outermost ',
             'level');
  105: write(output, 'fortran linkage cannot carry this');
  106: write(output, 'external names alike in their first ',
             'characters');
  107: write(output, 'not supported by this target');
  108: write(output, 'file name must be a string');
  109: write(output, 'invalid compiler directive');
  110: write(output, 'compiler directive not supported yet');
  111: write(output, 'goto out of a routine');
  112: write(output, 'invalid string length');
  113: write(output, 'unit not found');
  114: write(output, '"interface" expected');
  115: write(output, '"implementation" expected');
  116: write(output, 'invalid type cast');
  117: write(output, 'object type not allowed here');
  118: write(output, 'an override of a virtual method is virtual');
  119: write(output, 'not reachable from an asm block');
  120: write(output, '"asm" expected');
  121: write(output, 'break or continue outside a loop');
  122: write(output, 'a const parameter is not assigned');
  123: write(output, 'the PC''s, not supported here');
  124: write(output, 'Fail outside a constructor');
  125: write(output, 'units use each other');
  126: write(output, 'program parameter not declared as a variable');
  127: write(output, 'heading does not match the one before');
  128: write(output, 'include file not found');
  129: write(output, 'too many include files');
  130: write(output, 'a constructor cannot be virtual');
  131: write(output, 'not for a text file');
  132: write(output, 'Turbo''s files have no buffer, get or put');
   133: write(output, 'too many case constants')
   end
end;

{ an error is told at the symbol before }
procedure atprev;
begin
   symline := prevline;
   symfile := prevfile
end;

{ where an error is: its line, and the included file it is a line of }
procedure writeline;
var
   k: integer;
begin
   write(output, 'p7: line ', symline:1);
   if symfile > 0 then begin
      write(output, ' of ');
      for k := 1 to inclen[symfile] do
         write(output, incpool[incat[symfile] + k])
   end;
   write(output, ': ')
end;

procedure error(n: integer);
var
   k: integer;
begin
   errors := errors + 1;
   { an operand of the wrong type is found after the symbol that follows
     it has been read, which may be on a later line }
   if n in [29, 30, 31, 35, 43, 44, 53, 75, 76, 83, 87, 88, 100, 116,
            118, 127]
   then atprev;
   writeline;
   message(n);
   if n in [11, 113, 123, 125, 126, 128] then begin
      { which identifier }
      write(output, ': ');
      for k := 1 to idlen do write(output, idbuf[k])
   end;
   writeln(output);
   goto 99
end;

{ a constant expression's result does not fit: told as error tells one
  of the wrong type }
procedure overflow;
begin
   atprev;
   error(45)
end;

{ the PC's form w, refused by name }
procedure pcerror(w: pcword);
var
   k: integer;
begin
   idlen := 0;
   for k := 1 to 11 do
      if w[k] <> ' ' then begin
         idlen := idlen + 1;
         idbuf[idlen] := w[k]
      end;
   error(123)
end;

{ ------------------------------------------------------------ scanner }

{ the line (or piece) in srcline, to the listing: its number, or
  blanks for a long line's later pieces }
procedure listline;
var
   i: integer;
begin
   if srccont then write(output, ' ':6) else write(output, lineno:6);
   write(output, '  ');
   for i := 1 to srclen do write(output, srcline[i]);
   writeln(output)
end;

{ the generator's unit library (gen): ulib at unit nm's first line,
  true if there is one; ulib at that unit's end }
function gunitopen(var nm: idname; len: integer): boolean; forward;

function gulibend: boolean; forward;

{ the text being read, src or a unit's in ulib: at its end, at a line
  end, a character, the line end passed }
function ineof: boolean;
begin
   if curin = 0 then ineof := eof(src) else ineof := gulibend
end;

function ineoln: boolean;
begin
   if curin = 0 then ineoln := eoln(src) else ineoln := eoln(ulib)
end;

procedure inunread(c: char);
begin
   holdn := holdn + 1;
   holdch[holdn] := c
end;

procedure inread(var c: char);
begin
   if holdn > 0 then begin
      c := holdch[holdn];
      holdn := holdn - 1
   end else if curin = 0 then read(src, c) else read(ulib, c)
end;

procedure inreadln;
begin
   if curin = 0 then readln(src) else readln(ulib)
end;

{ the scanner set to read a text from its start: src again, or a
  unit's in ulib }
procedure starttext(which: integer);
begin
   curin := which;
   lineno := 1;
   curfile := 0;
   atend := false;
   needline := true;
   srclen := 0;
   srcpos := 1;
   srcmore := false;
   holdn := 0;
   pending := false;
   cdepth := 0;
   condskip := 0;
   ch := ' '
end;

{ the next piece of the text into srcline: up to linemax characters,
  the rest of the line left for the next }
procedure readline(cont: boolean);
var
   c: char;
begin
   srclen := 0;
   srcpos := 1;
   srccont := cont;
   { what caretnext put back first: it may be the line's last }
   while ((holdn > 0) or not ineof and not ineoln) and
         (srclen < linemax) do begin
      inread(c);
      srclen := srclen + 1;
      srcline[srclen] := c
   end;
   srcmore := false;
   if not ineof then
      if ineoln then inreadln
      else srcmore := true;
   if listing then listline
end;

{ ch := the next character of src, a blank at a line end }
procedure nextch;
var
   done: boolean;
begin
   if not atend and needline then begin
      needline := false;
      if ineof then atend := true else readline(false)
   end;
   if atend then
      ch := ' '
   else begin
      repeat
         done := true;
         if srcpos > srclen then
            if srcmore then begin
               readline(true);
               done := false
            end
      until done;
      if srcpos <= srclen then begin
         ch := srcline[srcpos];
         { a tab and the like are blanks, but in a string themselves }
         if (ord(ch) < ord(' ')) and not instring then ch := ' ';
         srcpos := srcpos + 1
      end else begin
         { the line end.  A line is counted only if more follows:
           run-time libraries differ on whether a last line without a
           line end has one }
         needline := true;
         if not ineof then lineno := lineno + 1;
         ch := ' '
      end
   end
end;

{ ------------------------------------------------------- real numbers }

function newreal(a0, a1, a2, a3: integer): integer;
begin
   if realtop = realmax then error(81);
   realtop := realtop + 1;
   with reals[realtop] do begin
      c0 := a0;
      c1 := a1;
      c2 := a2;
      c3 := a3;
      lab := 0
   end;
   newreal := realtop
end;

{ the next word of a comment's options, lower case, cut to 8 }
procedure optword(var w: optname; var n: integer);
var
   i: integer;
begin
   for i := 1 to 8 do w[i] := ' ';
   n := 0;
   while isletter[ch] do begin
      n := n + 1;
      if n <= 8 then w[n] := lower[ch];
      nextch
   end
end;

{ the next name of a comment's options, lower case; TP 5.5 compares
  the first 63 characters and passes over the rest }
procedure condword(var w: condname);
var
   i, n: integer;
begin
   for i := 1 to 63 do w[i] := ' ';
   while ch = ' ' do nextch;
   n := 0;
   while isletter[ch] or isdigit[ch] or (ch = '_') do begin
      n := n + 1;
      if n <= 63 then w[n] := lower[ch];
      nextch
   end;
   if n = 0 then error(109)
end;

{ a file's name in a comment's options, up to a blank or the closer,
  into idbuf: the symbol before is done with }
procedure incname;
var
   done: boolean;
begin
   while (ch = ' ') and not atend do nextch;
   idlen := 0;
   repeat
      done := atend or (ch = ' ') or (ch = '}') or (ch = '*');
      if not done then begin
         if idlen < maxidlen then begin
            idlen := idlen + 1;
            idbuf[idlen] := ch
         end;
         nextch
      end
   until done
end;

{ the driver's marks about the text of a file it has put in the place of
  its $I: $INCTEXT name, the text from the next line on; and $INCEND n
  name, back on line n of the file that included it (no name: the text
  itself) }
procedure incmark(start: boolean);
var
   i, k, n: integer;
   same: boolean;
begin
   n := 0;
   if not start then begin
      while ch = ' ' do nextch;
      while isdigit[ch] do begin
         n := n * 10 + ord(ch) - ord('0');
         nextch
      end
   end;
   incname;
   curfile := 0;
   if idlen > 0 then begin
      for i := 1 to inctop do
         if inclen[i] = idlen then begin
            same := true;
            for k := 1 to idlen do
               if incpool[incat[i] + k] <> idbuf[k] then same := false;
            if same then curfile := i
         end;
      if curfile = 0 then begin
         if (inctop = incmax) or (incpooltop + idlen > incpoolmax) then
            error(129);
         inctop := inctop + 1;
         incat[inctop] := incpooltop;
         inclen[inctop] := idlen;
         for k := 1 to idlen do incpool[incpooltop + k] := idbuf[k];
         incpooltop := incpooltop + idlen;
         curfile := inctop
      end
   end;
   lineno := n
end;

{ a name written in p7, 16 characters, as a $DEFINE's }
procedure defset(var w: condname; s: cond16);
var
   i: integer;
begin
   for i := 1 to 63 do w[i] := ' ';
   for i := 1 to 16 do w[i] := s[i]
end;

function defined(var w: condname): integer;
var
   i, k: integer;
begin
   k := 0;
   for i := 1 to deftop do
      if defs[i] = w then k := i;
   defined := k
end;

{ switch c (a letter) turned on or off }
procedure switch(c: char; on: boolean);
begin
   if not turbo then begin
      { Stanford Pascal's and Pascal/VS's letters; the others are
        passed over }
      if c = 'e' then extend := on;
      if c = 'l' then begin
         { the line holding the comment was read before the listing
           began }
         if on and not listing then listline;
         listing := on
      end
   end else if c = 'r' then
      rangecheck := on
   else if c = 'v' then
      vstrict := on
   else if c = 'i' then
      iochk := on
   else if c = 'q' then
      qcheck := on             { BP 7's overflow checks }
   else if c = 'b' then
      fullbool := on            { complete boolean evaluation }
   else if c = 's' then
      stackchk := on            { the stack checked at each call }
   else if c = 'n' then
      n87 := on                 { the 8087's reals: their output }
   else if (c <> 'a') and (c <> 'd') and (c <> 'e') and
               (c <> 'f') and (c <> 'l') and
               (c <> 'o') and (c <> 'g') and
               (c <> 'p') and (c <> 't') and (c <> 'x') and
               (c <> 'y') and (c <> 'k') and (c <> 'w') then
      error(109)       { the letters of TP 7 and BP 7 }
end;

{ A comment starting with '$' holds options.  Switches are letters
  each followed by + or -, separated by commas: Stanford Pascal's and
  Pascal/VS's in ISO mode (E+ takes the era's extensions, L+ lists),
  Turbo Pascal's in Turbo mode.  MODE TURBO and MODE ISO (Free
  Pascal's spelling) choose the dialect; in Turbo mode a directive
  with a parameter is Turbo's ($M sizes, passed over). }
procedure options;
var
   w: optname;
   cw: condname;
   n, k: integer;
   more, t, on: boolean;
   c: char;
begin
   if ch = '$' then begin
      nextch;
      more := true;
      while more do begin
         optword(w, n);
         more := false;
         if n = 0 then begin
            if turbo then error(109)
         end else if (n = 1) and ((ch = '+') or (ch = '-')) then begin
            switch(w[1], ch = '+');
            nextch;
            more := ch = ',';
            if more then nextch
         end else if turbo and ((w = 'ifdef   ') or (w = 'ifndef  ') or
                                (w = 'ifopt   ')) then begin
            { Turbo's conditionals: a false one's text passed over }
            if w = 'ifopt   ' then begin
               while ch = ' ' do nextch;
               c := lower[ch];
               nextch;
               on := ch = '+';
               nextch;
               if c = 'r' then t := rangecheck = on
               else if c = 'i' then t := iochk = on
               else if c = 'v' then t := vstrict = on
               else if c = 'b' then t := fullbool = on
               else if c = 's' then t := stackchk = on
               else if c = 'q' then t := qcheck = on
               else if c = 'n' then t := n87 = on
               else if (c = 'a') or (c = 'd') or (c = 'e') or
                       (c = 'f') or (c = 'l') or (c = 'o') or
                       (c = 'g') or (c = 'p') or (c = 't') or
                       (c = 'x') or (c = 'y') or (c = 'k') or
                       (c = 'w') then
                  t := not on
               else begin
                  error(109);
                  t := false
               end
            end else begin
               condword(cw);
               t := (defined(cw) <> 0) = (w = 'ifdef   ')
            end;
            if t then cdepth := cdepth + 1 else condskip := 1
         end else if turbo and (w = 'else    ') then begin
            if cdepth = 0 then error(109);
            condskip := 2
         end else if turbo and (w = 'endif   ') then begin
            if cdepth = 0 then error(109);
            cdepth := cdepth - 1
         end else if turbo and ((w = 'define  ') or (w = 'undef   '))
         then begin
            condword(cw);
            k := defined(cw);
            if w = 'define  ' then begin
               if k = 0 then begin
                  if deftop = 32 then error(109);
                  deftop := deftop + 1;
                  defs[deftop] := cw
               end
            end else if k <> 0 then begin
               defs[k] := defs[deftop];
               deftop := deftop - 1
            end
         end else if (n = 8) and
                     ((w = 'unittext') or (w = 'maintext')) then begin
            { the driver's marks between the texts of a Turbo program's
              units: each counts its lines from 1 }
            usedtext := w = 'unittext';
            lineno := 0;
            while (ch <> '}') and not atend do nextch
         end else if (w = 'inctext ') or (w = 'incend  ') then
            incmark(w = 'inctext ')
         else if w = 'unitlib ' then
            { the units a Turbo text uses found by name, in ulib }
            unitlib := true
         else if w = 'mode    ' then begin
            while ch = ' ' do nextch;
            optword(w, n);
            { Turbo's checks are off unless asked for; the main text
              read again after the unit library's units (unitlib)
              says Turbo again }
            if begun and not (turbo and (w = 'turbo   ')) then
               error(109);
            if (w = 'turbo   ') and not turbo then begin
               turbo := true;
               { a Turbo text file begins with TP's record }
               typs[ttext].size := typs[ttext].size + tprec
            end
            else if w = 'turbo   ' then
            else if w = 'iso     ' then turbo := false
            else error(109);
            rangecheck := not turbo
         end else if turbo then
            if (n = 1) and (w[1] = 'm') then
               { stack and heap sizes: nothing to do }
            else if (n = 1) and (w[1] = 'l') then
               { an object file of the PC's machine code to link }
               pcerror('{$L}       ')
            else if (n = 1) and (w[1] = 'i') then
               { a file to include, which the driver did not find }
               begin
                  incname;
                  error(128)
               end
            else
               error(109)
      end
   end
end;

{ After the opener: up to and past the closer, either kind (ISO
  6.1.8). }
{ Turbo: a false conditional's text passed over, to just after the
  $ELSE (elsestop: its text is then compiled) or $ENDIF that answers
  it; strings and comments are minded, nested conditionals counted }
procedure skipcond(elsestop: boolean);
var
   depth, n, line: integer;
   done, brace, closed: boolean;
   w: optname;
begin
   depth := 0;
   done := false;
   while not done do begin
      if atend then error(1);
      if ch = '''' then begin
         { a quote ends the string; a second one is a quote in it.
           A line end does not: the next line's first character is
           still to be read }
         line := lineno;
         nextch;
         closed := false;
         while not closed and not atend and (lineno = line) do
            if ch = '''' then begin
               nextch;
               if (ch = '''') and (lineno = line) then nextch
               else closed := true
            end else
               nextch
      end else if (ch = '{') or (ch = '(') then begin
         brace := ch = '{';
         nextch;
         if brace or (ch = '*') then begin
            if not brace then nextch;
            if ch = '$' then begin
               nextch;
               optword(w, n);
               if (w = 'inctext ') or (w = 'incend  ') then
                  incmark(w = 'inctext ')
               else if (w = 'ifdef   ') or (w = 'ifndef  ') or
                  (w = 'ifopt   ') then
                  depth := depth + 1
               else if w = 'endif   ' then begin
                  if depth = 0 then done := true
                  else depth := depth - 1
               end else if (w = 'else    ') and (depth = 0) and elsestop
               then begin
                  done := true;
                  cdepth := cdepth + 1
               end
            end;
            closed := false;
            while not closed do begin
               if atend then error(5);
               if brace then begin
                  closed := ch = '}';
                  nextch
               end else if ch = '*' then begin
                  nextch;
                  closed := ch = ')';
                  if closed then nextch
               end else
                  nextch
            end
         end
      end else
         nextch
   end
end;

procedure skipcomment(brace: boolean);
var
   done: boolean;
   k: integer;
begin
   options;
   repeat
      if atend then error(5);
      { Turbo's two kinds are distinct: only the opener's closer ends
        a comment, so the other kind's closer inside it is text }
      if (ch = '}') and (brace or not turbo) then
         done := true
      else if (ch = '*') and (not brace or not turbo) then begin
         nextch;
         done := ch = ')'
      end else begin
         nextch;
         done := false
      end
   until done;
   nextch;
   { a false conditional, or an $ELSE reached: its text passed over }
   if condskip <> 0 then begin
      k := condskip;
      condskip := 0;
      if k = 2 then cdepth := cdepth - 1;
      skipcond(k = 1)
   end
end;

{ 32-bit two's complement values as two 16-bit halves (0..65535 each),
  for the bit operations of Turbo's constants, without overflow }
procedure split16(v: integer; var h, l: integer);
var
   u: integer;
begin
   if v >= 0 then begin
      h := v div 65536;
      l := v mod 65536
   end else begin
      u := v + maxint + 1;       { v + 2^31 }
      h := u div 65536 + 32768;
      l := u mod 65536
   end
end;

function join16(h, l: integer): integer;
begin
   if h >= 32768 then join16 := (h - 65536) * 65536 + l
   else join16 := h * 65536 + l
end;

{ Turbo identifiers may hold an underscore }
function idchar(c: char): boolean;
begin
   idchar := isletter[c] or isdigit[c] or turbo and (c = '_')
end;

{ A used unit's implementation is not read: the text is passed over to
  the driver's next mark, a line beginning {$UNITTEXT or {$MAINTEXT. }
procedure skipunit;
var
   found: boolean;
   i: integer;
   w: optname;
begin
   found := false;
   while not found and not atend do
      if needline then begin
         needline := false;
         if ineof then atend := true else readline(false)
      end else begin
         if (srclen >= 10) and not srccont then
            if (srcline[1] = '{') and (srcline[2] = '$') then begin
               for i := 1 to 8 do w[i] := lower[srcline[i + 2]];
               found := (w = 'unittext') or (w = 'maintext')
            end;
         if not found then needline := true
      end;
   srcpos := 1;
   ch := ' '
end;

{ the current identifier is w (up to 14 letters, padded with blanks) }
function isword14(w: word14): boolean;
var
   i: integer;
   same: boolean;
begin
   same := true;
   for i := 1 to idlen do
      if same then same := idbuf[i] = w[i];
   isword14 := same
end;

{ the host's character for the machine's code v (gen): #n and ^X are
  the machine's codes, as chr is, whatever the host's characters }
function gcharof(v: integer): char; forward;

{ the control character ^c's code: c's place in @A..Z[\]^_, any case
  (the code, not the host's characters: EBCDIC's letters have gaps) }
function ctlin(s: ctlname; c: char): integer;
var
   k, n: integer;
begin
   n := -1;
   for k := 1 to 32 do
      if s[k] = c then n := k - 1;
   ctlin := n
end;

function ctlcode(c: char): integer;
var
   n: integer;
begin
   { a constant is no variable to index (ISO): passed by value }
   n := ctlin('@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_', c);
   if n < 0 then n := ctlin('@abcdefghijklmnopqrstuvwxyz[\]^_', c);
   ctlcode := n
end;

{ Turbo's ^X, a control character, at ch: ^ then one of @ to _ or a
  letter, then no identifier character.  A long line is read in
  pieces; the two characters may lie in the next piece }
function caretnext: boolean;
var
   c1, c2: char;
   have1, have2, ok: boolean;
begin
   ok := false;
   have1 := false;
   have2 := false;
   if turbo and (ch = '^') then begin
      if srcpos <= srclen then begin
         c1 := srcline[srcpos];
         have1 := true;
         if srcpos + 1 <= srclen then begin
            c2 := srcline[srcpos + 1];
            have2 := true
         end
      end;
      if not have2 and srcmore and not ineof and not ineoln then
         if not have1 then begin
            inread(c1);
            have1 := true;
            if not ineof and not ineoln then begin
               inread(c2);
               have2 := true;
               inunread(c2)
            end;
            inunread(c1)
         end else begin
            inread(c2);
            have2 := true;
            inunread(c2)
         end;
      if have1 then begin
         ok := ctlcode(c1) >= 0;
         if ok and have2 then ok := not idchar(c2)
      end
   end;
   caretnext := ok
end;

procedure getsym;
var
   i, lo, hi, mid, d, startline, e10, ex: integer;
   key: kwname;
   done, isreal, eneg: boolean;
begin
   prevline := symline;
   prevfile := symfile;
   { after an identifier, ) or ], ^ dereferences }
   caretok := not (sy in [sident, srparen, srbrack, sarrow]);
   caretlone := false;
   if pending then begin
      sy := pendsy;
      pending := false
   end else begin
      repeat
         { blanks }
         while (ch = ' ') and not atend do nextch;
         symline := lineno;
         symfile := curfile;
         done := true;
         if atend then
            sy := seof
         else if isletter[ch] or turbo and (ch = '_') then begin
            idlen := 0;
            while idchar(ch) do begin
               if idlen = maxidlen then error(7);
               idlen := idlen + 1;
               idbuf[idlen] := lower[ch];
               nextch
            end;
            sy := sident;
            if idlen <= 9 then begin
               for i := 1 to 9 do
                  if i <= idlen then key[i] := idbuf[i]
                  else key[i] := ' ';
               lo := 1;
               hi := nkw;
               while lo <= hi do begin
                  mid := (lo + hi) div 2;
                  if kw[mid] = key then begin
                     sy := kwsy[mid];
                     lo := hi + 1
                  end else if kw[mid] < key then
                     lo := mid + 1
                  else
                     hi := mid - 1
               end;
               { Turbo's reserved words; identifiers in ISO 7185 }
               if turbo and (sy = sident) then
                  if key = 'shl      ' then sy := sshl
                  else if key = 'shr      ' then sy := sshr
                  else if key = 'xor      ' then sy := sxor
                  else if key = 'string   ' then sy := sstrkw
                  else if key = 'unit     ' then sy := sunitkw
                  else if key = 'interface' then sy := sinterface
                  else if key = 'uses     ' then sy := suses
                  else if key = 'object   ' then sy := sobject
                  else if key = 'asm      ' then sy := sasm
                  else if key = 'inherited' then sy := sinherited
            end;
            if turbo and (idlen = 14) then
               if isword14('implementation') then sy := simpl;
            if turbo and (idlen = 11) then
               if isword14('constructor   ') then sy := sctor;
            if turbo and (idlen = 10) then
               if isword14('destructor    ') then sy := sdtor
         end else if turbo and (ch = '$') then begin
            { Turbo's hexadecimal: up to 32 bits, two's complement }
            nextch;
            hi := 0;
            lo := 0;
            i := 0;
            while isdigit[ch] or (lower[ch] >= 'a') and
                  (lower[ch] <= 'f') do begin
               if isdigit[ch] then d := ord(ch) - ord('0')
               else d := ord(lower[ch]) - ord('a') + 10;
               lo := lo * 16 + d;
               hi := hi * 16 + lo div 65536;
               lo := lo mod 65536;
               if hi > 65535 then error(3);
               i := i + 1;
               nextch
            end;
            if i = 0 then error(80);
            ival := join16(hi, lo);
            sy := snumber
         end else if isdigit[ch] then begin
            realnd := 0;
            while isdigit[ch] do begin
               if realnd = maxidlen then error(3);
               realnd := realnd + 1;
               realdig[realnd] := ord(ch) - ord('0');
               nextch
            end;
            isreal := false;
            e10 := 0;
            if ch = '.' then begin
               nextch;
               if ch = '.' then begin
                  nextch;
                  pending := true;
                  pendsy := sdotdot
               end else if ch = ')' then begin
                  nextch;
                  pending := true;
                  pendsy := srbrack
               end else begin
                  { Turbo takes 1.e3, though not 1. }
                  if not isdigit[ch] then
                     if not turbo or (lower[ch] <> 'e') then error(80);
                  isreal := true;
                  while isdigit[ch] do begin
                     if realnd = maxidlen then error(3);
                     realnd := realnd + 1;
                     realdig[realnd] := ord(ch) - ord('0');
                     e10 := e10 - 1;
                     nextch
                  end
               end
            end;
            { an e after a pending .. or .) is the next token }
            if not pending then
            if (ch = 'e') or (ch = 'E') then begin
               isreal := true;
               nextch;
               eneg := ch = '-';
               if (ch = '+') or (ch = '-') then nextch;
               if not isdigit[ch] then error(80);
               ex := 0;
               while isdigit[ch] do begin
                  if ex < 10000 then ex := ex * 10 + ord(ch) - ord('0');
                  nextch
               end;
               if eneg then e10 := e10 - ex else e10 := e10 + ex
            end;
            if not pending then
               { ISO 6.1.10: a separator between a number and a word;
                 Turbo needs none }
               if idchar(ch) and not isdigit[ch] and not turbo then
                  error(93);
            if isreal then begin
               sy := srealnum;
               realexp := e10
            end else begin
               ival := 0;
               for i := 1 to realnd do begin
                  d := realdig[i];
                  if ival > (maxint - d) div 10 then error(3);
                  ival := ival * 10 + d
               end;
               sy := snumber
            end
         end else if (ch = '''') or turbo and (ch = '#') or
                     caretok and caretnext then begin
            strlen := 0;
            caretlone := ch = '^';
            repeat
               if ch = '^' then begin
                  { Turbo: ^M, a control character }
                  nextch;
                  if strlen = strmax then error(8);
                  strlen := strlen + 1;
                  strbuf[strlen] := gcharof(ctlcode(ch));
                  caretch := lower[ch];
                  nextch
               end else if ch = '#' then begin
                  { Turbo: #13, #$0D, a character by its code }
                  nextch;
                  d := 0;
                  i := 0;
                  if ch = '$' then begin
                     nextch;
                     while isdigit[ch] or (lower[ch] >= 'a') and
                           (lower[ch] <= 'f') do begin
                        if isdigit[ch] then
                           d := d * 16 + ord(ch) - ord('0')
                        else
                           d := d * 16 + ord(lower[ch]) - ord('a') + 10;
                        if d > 9999999 then error(3);
                        i := i + 1;
                        nextch
                     end
                  end else
                     while isdigit[ch] do begin
                        d := d * 10 + ord(ch) - ord('0');
                        if d > 9999999 then error(3);
                        i := i + 1;
                        nextch
                     end;
                  if i = 0 then error(80);
                  d := d mod 256;      { TP takes the low byte }
                  if strlen = strmax then error(8);
                  strlen := strlen + 1;
                  strbuf[strlen] := gcharof(d)
               end else begin
                  startline := lineno;
                  instring := true;
                  nextch;
                  repeat
                     if atend or (lineno <> startline) then error(4);
                     if ch = '''' then begin
                        instring := false;
                        nextch;
                        if ch = '''' then begin
                           instring := true;
                           if strlen = strmax then error(8);
                           strlen := strlen + 1;
                           strbuf[strlen] := '''';
                           nextch;
                           done := false
                        end else
                           done := true
                     end else begin
                        { TP passes over a zero }
                        if not turbo or (ord(ch) <> 0) then begin
                           if strlen = strmax then error(8);
                           strlen := strlen + 1;
                           strbuf[strlen] := ch
                        end;
                        nextch;
                        done := false
                     end
                  until done
               end
            { Turbo: 'abc'#13#10'def' is one string, ^M^J too }
            until not (turbo and ((ch = '#') or (ch = '''') or
                                  caretnext));
            if strlen > 1 then caretlone := false;
            done := true;
            { Turbo has the empty string }
            if (strlen = 0) and not turbo then error(89);
            sy := sstring
         end else if ch = '{' then begin
            nextch;
            skipcomment(true);
            done := false
         end else begin
            sy := seof;
            if ch = '+' then begin sy := splus; nextch end
            else if ch = '-' then begin sy := sminus; nextch end
            else if ch = '*' then begin sy := sstar; nextch end
            else if ch = '/' then begin sy := sslash; nextch end
            else if ch = '=' then begin sy := seql; nextch end
            else if ch = ',' then begin sy := scomma; nextch end
            else if ch = ';' then begin sy := ssemicolon; nextch end
            else if ch = '^' then begin sy := sarrow; nextch end
            else if ch = '@' then begin
               { ISO's other ^; Turbo's address of }
               if turbo then sy := sat else sy := sarrow;
               nextch
            end
            else if ch = '[' then begin sy := slbrack; nextch end
            else if ch = ']' then begin sy := srbrack; nextch end
            else if ch = ')' then begin sy := srparen; nextch end
            else if ch = '<' then begin
               nextch;
               sy := slss;
               if ch = '=' then begin sy := sleq; nextch end
               else if ch = '>' then begin sy := sneq; nextch end
            end else if ch = '>' then begin
               nextch;
               sy := sgtr;
               if ch = '=' then begin sy := sgeq; nextch end
            end else if ch = ':' then begin
               nextch;
               sy := scolon;
               if ch = '=' then begin sy := sbecomes; nextch end
            end else if ch = '.' then begin
               nextch;
               sy := speriod;
               if ch = '.' then begin sy := sdotdot; nextch end
               else if ch = ')' then begin sy := srbrack; nextch end
            end else if ch = '(' then begin
               nextch;
               sy := slparen;
               if ch = '.' then begin sy := slbrack; nextch end
               else if ch = '*' then begin
                  nextch;
                  skipcomment(false);
                  done := false
               end
            end else
               error(6)
         end
      until done
   end
end;

{ ------------------------------------------------------- symbol table }

function samename(i: integer): boolean;
var
   k, p: integer;
   same: boolean;
begin
   same := syms[i].len = idlen;
   if same then begin
      p := syms[i].name;
      k := 1;
      while same and (k <= idlen) do begin
         same := pool[p + k - 1] = idbuf[k];
         k := k + 1
      end
   end;
   samename := same
end;

{ the innermost declaration of the identifier in idbuf, or 0.  With
  Turbo's units: the text's own names, then those of the units it uses
  (not of the units they use), then their interfaces, the last used
  first, and the standard names }
function lookup: integer;
var
   i, k, found: integer;
begin
   found := 0;
   i := symtop;
   while (i > unitend) and (found = 0) do
      if samename(i) then found := i else i := i - 1;
   if (found = 0) and (unitend > 0) then begin
      for k := 1 to vistop do
         if samename(ufirst[vis[k]] - 1) then
            found := ufirst[vis[k]] - 1;
      k := vistop;
      while (k > 0) and (found = 0) do begin
         i := ulast[vis[k]];
         while (i >= ufirst[vis[k]]) and (found = 0) do
            if samename(i) then found := i else i := i - 1;
         k := k - 1
      end;
      i := stdtop;
      while (i > 0) and (found = 0) do
         if samename(i) then found := i else i := i - 1;
      { a unit used at second hand is known by its name, as in TP: its
        exports are unit.name }
      for k := 1 to unittop do
         if (found = 0) and (ufirst[k] > 0) then
            if samename(ufirst[k] - 1) then found := ufirst[k] - 1
   end;
   lookup := found
end;

{ the identifier in idbuf, declared in the innermost scope }
function enter(c: idclass): integer;
var
   i, k: integer;
begin
   for i := scopesym[scopetop] to symtop do
      if samename(i) then error(10);
   i := lookup;     { an outer one of the name, already used in this
                      block? }
   if i > 0 then
      { Turbo has no such rule: char may be a type, then a variable }
      if (syms[i].usedid = scopeid[scopetop]) and not turbo then
         error(94);
   if symtop = symmax then error(9);
   if pooltop + idlen > poolmax then error(51);
   symtop := symtop + 1;
   with syms[symtop] do begin
      name := pooltop + 1;
      len := idlen;
      for k := 1 to idlen do pool[pooltop + k] := idbuf[k];
      cls := c;
      typ := 0;
      lev := level;
      adr := 0;
      val := 0;
      isvarpar := false;
      npar := 0;
      nw := 0;
      par := 0;
      fwd := false;
      isformal := false;
      threat := false;
      resset := false;
      usedid := 0;
      ext := 0;
      unit := 0;
      uord := 0;
      objt := 0;
      isconstpar := false;
      alias := false;
      isparam := false
   end;
   pooltop := pooltop + idlen;
   enter := symtop
end;

procedure openscope;
begin
   if scopetop = scopemax then error(48);
   scopetop := scopetop + 1;
   scopesym[scopetop] := symtop + 1;
   scopepool[scopetop] := pooltop;
   scopelab[scopetop] := labtop + 1;
   scopeserial := scopeserial + 1;
   scopeid[scopetop] := scopeserial
end;

procedure closescope;
begin
   symtop := scopesym[scopetop] - 1;
   pooltop := scopepool[scopetop];
   labtop := scopelab[scopetop] - 1;
   scopetop := scopetop - 1
end;

function newtype(f: typform; s: integer): integer;
begin
   if typtop = typmax then error(49);
   typtop := typtop + 1;
   with typs[typtop] do begin
      form := f;
      size := s;
      base := 0;
      idx := 0;
      lo := 0;
      hi := 0;
      pk := false;
      packd := false;
      fld := 0;
      cf := false;
      bnd := 0;
      blev := 0;
      bnm := 0;
      bl1 := 0;
      bl2 := 0;
      isobj := false;
      parent := 0;
      vmtoff := -1;
      vmtlab := 0;
      nvirt := 0;
      vmtsym := 0;
      openarr := false
   end;
   newtype := typtop
end;

{ the label numbered n declared in the innermost scope, or 0 }
function findlab(n: integer): integer;
var
   i, found: integer;
begin
   found := 0;
   for i := scopelab[scopetop] to labtop do
      if labs[i].num = n then found := i;
   findlab := found
end;

{ ------------------------------------------------------- initialising }

procedure setkw(i: integer; k: kwname; s: symbol);
begin
   kw[i] := k;
   kwsy[i] := s
end;

{ a required identifier, from its name padded to nine characters }
function stdid(k: kwname; c: idclass): integer;
var
   i: integer;
begin
   idlen := 0;
   for i := 1 to 9 do
      if k[i] <> ' ' then begin
         idlen := idlen + 1;
         idbuf[idlen] := k[i]
      end;
   stdid := enter(c)
end;

procedure initscanner;
var
   ups, lows: packed array [1..26] of char;
   digs: packed array [1..10] of char;
   c: char;
   i: integer;
begin
   ups := 'ABCDEFGHIJKLMNOPQRSTUVWXYZ';
   lows := 'abcdefghijklmnopqrstuvwxyz';
   digs := '0123456789';
   for c := chr(0) to chr(255) do begin
      lower[c] := c;
      isletter[c] := false;
      isdigit[c] := false
   end;
   for i := 1 to 26 do begin
      lower[ups[i]] := lows[i];
      isletter[ups[i]] := true;
      isletter[lows[i]] := true
   end;
   for i := 1 to 10 do isdigit[digs[i]] := true;
   extend := false;
   unitmode := false;
   turbo := false;
   rangecheck := true;
   begun := false;
   vstrict := true;
   iochk := true;
   qcheck := false;
   fullbool := false;
   stackchk := true;
   n87 := false;
   tufile := 0;
   caretok := false;
   caretlone := false;
   sy := ssemicolon;        { none yet: the first getsym asks after it }
   caretch := ' ';
   looptop := 0;
   unittop := 0;
   vistop := 0;
   unitend := 0;
   { TP 5.5's own symbols: VER55, and MSDOS, which selects the code
     written for TP under DOS (what p7's Turbo mode is); not CPU86 or
     CPU87, the PC's.  And the machine's, CPUSLOW32 or CPU370, for a
     shared unit's asm blocks }
   deftop := 3;
   defset(defs[1], 'ver55           ');
   defset(defs[2], 'msdos           ');
   defset(defs[3], cpusym);      { the generator's: its asm blocks }
   cdepth := 0;
   condskip := 0;
   curunit := 0;
   textunit := 0;
   curin := 0;
   unitlib := false;
   usedtext := false;
   ininterface := false;
   headonly := false;
   crtused := false;
   tptr := 0;
   tvoid := 0;
   { every mode: ISO's factor asks whether a type is string[0]'s }
   for i := 0 to 255 do tpstrs[i] := 0;
   sigcount := 0;
   callvia := false;
   selfvia := false;
   methcalled := false;
   methfunc := false;
   astarget := false;
   asmbody := false;
   selftyp := 0;
   deftype := 0;
   ownunit := false;
   declunit := 0;
   setkw(1, 'and      ', sand);
   setkw(2, 'array    ', sarray);
   setkw(3, 'begin    ', sbegin);
   setkw(4, 'case     ', scase);
   setkw(5, 'const    ', sconst);
   setkw(6, 'div      ', sdiv);
   setkw(7, 'do       ', sdo);
   setkw(8, 'downto   ', sdownto);
   setkw(9, 'else     ', selse);
   setkw(10, 'end      ', send);
   setkw(11, 'file     ', sfile);
   setkw(12, 'for      ', sfor);
   setkw(13, 'function ', sfunction);
   setkw(14, 'goto     ', sgoto);
   setkw(15, 'if       ', sif);
   setkw(16, 'in       ', sin);
   setkw(17, 'label    ', slabel);
   setkw(18, 'mod      ', smod);
   setkw(19, 'nil      ', snil);
   setkw(20, 'not      ', snot);
   setkw(21, 'of       ', sof);
   setkw(22, 'or       ', sor);
   setkw(23, 'packed   ', spacked);
   setkw(24, 'procedure', sprocedure);
   setkw(25, 'program  ', sprogram);
   setkw(26, 'record   ', srecord);
   setkw(27, 'repeat   ', srepeat);
   setkw(28, 'set      ', sset);
   setkw(29, 'then     ', sthen);
   setkw(30, 'to       ', sto);
   setkw(31, 'type     ', stype);
   setkw(32, 'until    ', suntil);
   setkw(33, 'var      ', svar);
   setkw(34, 'while    ', swhile);
   setkw(35, 'with     ', swith);
   lineno := 1;
   instring := false;
   symline := 1;
   prevline := 1;
   curfile := 0;
   symfile := 0;
   prevfile := 0;
   inctop := 0;
   incpooltop := 0;
   atend := false;
   needline := true;
   srclen := 0;
   srcpos := 1;
   srcmore := false;
   srccont := false;
   holdn := 0;
   listing := false;
   pending := false;
   ch := ' ';
   pooltop := 0;
   symtop := 0;
   scopetop := 0;
   partop := 0;
   parpooltop := 0;
   casetop := 0;
   fldtop := 0;
   fwdtop := 0;
   withtop := 0;
   realtop := 0;
   pptop := 0;
   fortop := 0;
   scopeserial := 0;
   seqtop := 0;
   curseq := 0;
   stmtdepth := 0;
   pendtop := 0;
   lastvar := 0;
   intypepart := false;
   typtop := 0;
   labtop := 0;
   level := 0;
   errors := 0
end;

{ -------------------------------------------------------------- types }

{ the type a subrange is of; any other type itself }
function host(t: integer): integer;
begin
   if typs[t].form = fsubr then host := typs[t].base else host := t
end;

function isordinal(t: integer): boolean;
begin
   isordinal := typs[host(t)].form in [fint, fbool, fchar, fenum]
end;

{ held in a word, loaded and stored whole: ordinals and pointers }
function isscalar(t: integer): boolean;
begin
   isscalar := typs[t].form in
               [fint, fbool, fchar, fenum, fsubr, fpointer, freal,
                fproc]
end;

{ the bounds of an ordinal type other than integer }
procedure bounds(t: integer; var lo, hi: integer);
begin
   if typs[t].form = fint then error(62);
   if typs[t].form = fbool then begin lo := 0; hi := 1 end
   else if typs[t].form = fchar then begin lo := 0; hi := 255 end
   else begin
      lo := typs[t].lo;
      hi := typs[t].hi
   end
end;

{ fits in a byte, as an element of a packed array }
function bytesized(t: integer): boolean;
begin
   if typs[t].form in [fbool, fchar] then bytesized := true
   else if typs[t].form = fenum then bytesized := typs[t].hi <= 255
   else if typs[t].form = fsubr then
      bytesized := (typs[t].lo >= 0) and (typs[t].hi <= 255)
   else bytesized := false
end;

function isfile(t: integer): boolean;
begin
   isfile := typs[t].form = ffile
end;

{ a file, or a structure with a file in it }
function hasfile(t: integer): boolean;
var
   f: integer;
   h: boolean;
begin
   if typs[t].form = ffile then hasfile := true
   else if typs[t].form = farray then hasfile := hasfile(typs[t].base)
   else if typs[t].form = frecord then begin
      h := false;
      f := typs[t].fld;
      while f <> 0 do begin
         { an object's methods are among its fields: not storage }
         if flds[f].meth = 0 then
            if hasfile(flds[f].typ) then h := true;
         f := flds[f].next
      end;
      hasfile := h
   end else
      hasfile := false
end;

function istext(t: integer): boolean;
begin
   istext := (typs[t].form = ffile) and (typs[t].lo = 1)
end;

{ a string type: packed array [1..n] of char, n > 1 }
function isstring(t: integer): boolean;
begin
   isstring := false;
   { Turbo packs every array to the byte: one of char is a string
     whether or not it says packed, and whatever its bounds }
   if (typs[t].form = farray) and not typs[t].cf then
      if (typs[t].pk or turbo) and (typs[t].base = tchar) then
         if typs[typs[t].idx].form = fsubr then
            if typs[typs[t].idx].base = tint then
               if turbo then
                  isstring := typs[t].hi > typs[t].lo
               else
                  isstring := (typs[t].lo = 1) and (typs[t].hi > 1)
end;

{ a string type's characters: an ISO one's from 1, a Turbo char
  array's any bounds }
function strcount(t: integer): integer;
begin
   strcount := typs[t].hi - typs[t].lo + 1
end;

{ the type of a string constant of n characters }
function strtype(n: integer): integer;
var
   t, ix: integer;
begin
   if strtypes[n] = 0 then begin
      ix := newtype(fsubr, scalarsize);
      typs[ix].base := tint;
      typs[ix].lo := 1;
      typs[ix].hi := n;
      t := newtype(farray, n);
      typs[t].base := tchar;
      typs[t].idx := ix;
      typs[t].lo := 1;
      typs[t].hi := n;
      typs[t].pk := true;
      typs[t].packd := true;
      strtypes[n] := t
   end;
   strtype := strtypes[n]
end;

{ set of the host type h }
function setof(h: integer): integer;
var
   t: integer;
begin
   if settypes[h] = 0 then begin
      t := newtype(fset, setsize);
      typs[t].base := h;
      settypes[h] := t
   end;
   setof := settypes[h]
end;

{ two types an operator may take together }
{ object type b is a, or descends from it }
function isancestor(a, b: integer): boolean;
begin
   while (b <> 0) and (b <> a) do b := typs[b].parent;
   isancestor := (b = a) and (a <> 0)
end;

function compatible(a, b: integer): boolean;
var
   c: boolean;
begin
   c := host(a) = host(b);
   if not c then
      c := ((host(a) = tint) and (b = treal)) or
           ((a = treal) and (host(b) = tint));
   if not c then
      if (typs[a].form = fset) and (typs[b].form = fset) then
         c := (a = tempty) or (b = tempty) or
              (host(typs[a].base) = host(typs[b].base))
      else if (typs[a].form = fpointer) and
         (typs[b].form = fpointer) then
         { Turbo's pointer goes with any }
         c := (a = tnil) or (b = tnil) or turbo and
              ((a = tptr) or (b = tptr) or
               (typs[a].base <> 0) and (typs[b].base <> 0) and
               isancestor(typs[a].base, typs[b].base))
      else if typs[a].isobj and typs[b].isobj then
         { Turbo: a descendant where its ancestor goes }
         c := isancestor(a, b)
      else if (typs[a].form = fproc) and (b = tnil) or
              (typs[b].form = fproc) and (a = tnil) then
         c := true
      else if isstring(a) and isstring(b) then
         c := strcount(a) = strcount(b);
   compatible := c
end;
