program bpprivx;
{ BP 7's private: another unit's private field is not to be seen }
uses acct;
var a: account;
begin
   a.Init(1);
   writeln(a.total)
end.
