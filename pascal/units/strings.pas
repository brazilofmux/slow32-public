unit strings;
{ Borland Pascal 7's Strings unit: null-terminated strings through
  PChar, in Pascal on PChar's extended syntax (p[i], p + n, p - q). }
interface
function strlen(str: pchar): word;
function strend(str: pchar): pchar;
function strmove(dest, source: pchar; count: word): pchar;
function strcopy(dest, source: pchar): pchar;
function strecopy(dest, source: pchar): pchar;
function strlcopy(dest, source: pchar; maxlen: word): pchar;
function strpcopy(dest: pchar; source: string): pchar;
function strcat(dest, source: pchar): pchar;
function strlcat(dest, source: pchar; maxlen: word): pchar;
function strcomp(str1, str2: pchar): integer;
function stricomp(str1, str2: pchar): integer;
function strlcomp(str1, str2: pchar; maxlen: word): integer;
function strlicomp(str1, str2: pchar; maxlen: word): integer;
function strscan(str: pchar; chr: char): pchar;
function strrscan(str: pchar; chr: char): pchar;
function strpos(str1, str2: pchar): pchar;
function strupper(str: pchar): pchar;
function strlower(str: pchar): pchar;
function strpas(str: pchar): string;
function strnew(str: pchar): pchar;
procedure strdispose(str: pchar);
implementation

function strlen(str: pchar): word;
var n: word;
begin
   n := 0;
   while str[n] <> #0 do n := n + 1;
   strlen := n
end;

function strend(str: pchar): pchar;
begin
   strend := str + strlen(str)
end;

{ count characters from source to dest, overlapping or not }
function strmove(dest, source: pchar; count: word): pchar;
begin
   if count > 0 then move(source^, dest^, count);
   strmove := dest
end;

function strcopy(dest, source: pchar): pchar;
begin
   move(source^, dest^, strlen(source) + 1);
   strcopy := dest
end;

{ as strcopy, the terminator's place returned }
function strecopy(dest, source: pchar): pchar;
var n: word;
begin
   n := strlen(source);
   move(source^, dest^, n + 1);
   strecopy := dest + n
end;

function strlcopy(dest, source: pchar; maxlen: word): pchar;
var n: word;
begin
   n := 0;
   while (n < maxlen) and (source[n] <> #0) do begin
      dest[n] := source[n];
      n := n + 1
   end;
   dest[n] := #0;
   strlcopy := dest
end;

function strpcopy(dest: pchar; source: string): pchar;
begin
   if length(source) > 0 then move(source[1], dest^, length(source));
   dest[length(source)] := #0;
   strpcopy := dest
end;

function strcat(dest, source: pchar): pchar;
begin
   strcopy(strend(dest), source);
   strcat := dest
end;

{ source after dest, the whole no longer than maxlen }
function strlcat(dest, source: pchar; maxlen: word): pchar;
var n: word;
begin
   n := strlen(dest);
   if n < maxlen then strlcopy(dest + n, source, maxlen - n);
   strlcat := dest
end;

{ the cases without arithmetic on the character set: upcase, and its
  inverse found by trying, as EBCDIC's letters are 64 apart and have
  gaps (pasc370's) }
function upc(c: char): char;
begin
   upc := upcase(c)
end;

function lowc(c: char): char;
var l: char;
begin
   lowc := c;
   if (c >= 'A') and (c <= 'Z') then begin
      l := chr(ord(c) - ord('A') + ord('a'));
      if upcase(l) = c then lowc := l
   end
end;

{ the first difference, as a difference of characters; up to maxlen
  of them, 65535 for no limit; case folded if fold }
function cmp(s1, s2: pchar; maxlen: word; fold: boolean): integer;
var n: word; a, b: char;
begin
   n := 0;
   cmp := 0;
   while n < maxlen do begin
      a := s1[n];
      b := s2[n];
      if fold then begin
         a := upc(a);
         b := upc(b)
      end;
      if a <> b then begin
         cmp := ord(a) - ord(b);
         n := maxlen
      end else if a = #0 then
         n := maxlen
      else
         n := n + 1
   end
end;

function strcomp(str1, str2: pchar): integer;
begin
   strcomp := cmp(str1, str2, 65535, false)
end;

function stricomp(str1, str2: pchar): integer;
begin
   stricomp := cmp(str1, str2, 65535, true)
end;

function strlcomp(str1, str2: pchar; maxlen: word): integer;
begin
   strlcomp := cmp(str1, str2, maxlen, false)
end;

function strlicomp(str1, str2: pchar; maxlen: word): integer;
begin
   strlicomp := cmp(str1, str2, maxlen, true)
end;

{ the first chr in str, its terminator found for #0; nil if none }
function strscan(str: pchar; chr: char): pchar;
var n: word;
begin
   n := 0;
   while (str[n] <> chr) and (str[n] <> #0) do n := n + 1;
   if str[n] = chr then strscan := str + n else strscan := nil
end;

function strrscan(str: pchar; chr: char): pchar;
var n: word; r: pchar;
begin
   r := nil;
   n := 0;
   repeat
      if str[n] = chr then r := str + n;
      n := n + 1
   until str[n - 1] = #0;
   strrscan := r
end;

function strpos(str1, str2: pchar): pchar;
var n, m: word;
begin
   strpos := nil;
   m := strlen(str2);
   n := 0;
   while str1[n] <> #0 do begin
      if strlcomp(str1 + n, str2, m) = 0 then begin
         strpos := str1 + n;
         exit
      end;
      n := n + 1
   end;
   if m = 0 then strpos := str1
end;

function strupper(str: pchar): pchar;
var n: word;
begin
   n := 0;
   while str[n] <> #0 do begin
      str[n] := upc(str[n]);
      n := n + 1
   end;
   strupper := str
end;

function strlower(str: pchar): pchar;
var n: word;
begin
   n := 0;
   while str[n] <> #0 do begin
      str[n] := lowc(str[n]);
      n := n + 1
   end;
   strlower := str
end;

function strpas(str: pchar): string;
var s: string; n: word;
begin
   s := '';
   if str <> nil then begin
      n := 0;
      while (str[n] <> #0) and (n < 255) do begin
         s := s + str[n];
         n := n + 1
      end
   end;
   strpas := s
end;

{ a copy on the heap; nil for nil or the empty string, as BP 7 has it }
function strnew(str: pchar): pchar;
var p: pchar; n: word;
begin
   strnew := nil;
   if str <> nil then begin
      n := strlen(str);
      if n > 0 then begin
         getmem(p, n + 1);
         move(str^, p^, n + 1);
         strnew := p
      end
   end
end;

procedure strdispose(str: pchar);
begin
   if str <> nil then freemem(str, strlen(str) + 1)
end;

end.
