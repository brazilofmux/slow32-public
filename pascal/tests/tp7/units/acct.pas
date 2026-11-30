unit acct;
{ an object with private fields: its own methods reach them, its users
  cannot }
interface
type
   account = object
      constructor Init(start: longint);
      procedure Deposit(n: longint);
      function Balance: longint;
   private
      total: longint;
      moves: integer;
   public
      owner: string[10];
   end;
implementation
constructor account.Init(start: longint);
begin
   total := start;
   moves := 0;
   owner := 'nobody'
end;
procedure account.Deposit(n: longint);
begin
   total := total + n;
   inc(moves)
end;
function account.Balance: longint;
begin
   Balance := total * 1000 + moves
end;
end.
