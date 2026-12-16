program tpdosmsc;
{ Dos: room on the disk, and DOS's two switches }
uses dos;
var b: boolean;
begin
   writeln(diskfree(0) > 1000, ' ', disksize(0) > 1000, ' ',
           diskfree(25));
   getverify(b); writeln(b);
   setverify(true);
   getverify(b); writeln(b);
   setverify(false);
   getcbreak(b); writeln(b);
   setcbreak(true);
   getcbreak(b); writeln(b)
end.
