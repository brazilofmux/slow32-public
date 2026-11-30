program bpprivate;
{ BP 7's private: a unit's object (units/acct.pas), its private fields
  reached through its methods; its public one as any }
uses acct;
var a: account;
begin
   a.Init(100);
   a.Deposit(50);
   a.Deposit(-20);
   a.owner := 'alice';
   writeln(a.Balance, ' ', a.owner)
end.
