--  The result of a function is finalized if only a component of it is used
with Tickets; use Tickets; use Tickets.Office;
procedure Selection is
   X : Integer;
   T : Ticket;
   Failure : exception;

   function In_Return return Integer is
   begin
      return New_Wallet (2).First.Number;
   end In_Return;

   function Component_Returned return Ticket is
   begin
      return New_Wallet (3).First;
   end Component_Returned;

   function In_Expression return Integer is (New_Ticket (4).Number);

   function Countdown (N : Integer) return Integer is
   begin
      if New_Ticket (N).Number = 0 then
         return 0;
      end if;
      return 1 + Countdown (N - 1);
   end Countdown;

   procedure Look (T : Ticket) is
   begin
      Show ("look", T.Number);
   end Look;

   generic
      type Item is private;
   package Copies is
      function Copy (X : Item) return Item;
   end Copies;
   package body Copies is
      function Copy (X : Item) return Item is (X);
   end Copies;
   package Envelopes is new Copies (Envelope);
   package Wallets is new Copies (Wallet);
begin
   Title ("assignment");
   X := New_Ticket (1).Number;
   Show ("X", X);
   Title ("nested");
   X := New_Outer (1).Inner.First.Number;
   Show ("X", X);
   Title ("single component");
   X := New_Envelope (1).Inside.Number;
   Show ("X", X);
   Title ("array");
   X := New_Roll (3) (2).Number + New_Roll (2)'Length;
   Show ("X", X);
   Title ("prefix in prefix");
   X := New_Ticket (New_Ticket (5).Number + 1).Number;
   Show ("X", X);
   Title ("copy of a component");
   T := New_Wallet (6).First;
   Show ("T", T.Number);
   T := New_Envelope (7).Inside;
   Show ("T", T.Number);
   T := Component_Returned;
   Show ("T", T.Number);
   T.Finalize;
   Title ("copy as initial value");
   declare
      A : Ticket := New_Wallet (1).First;
      B : Ticket := New_Envelope (2).Inside;
      C : Wallet := New_Outer (3).Inner;
   begin
      Show ("A", A.Number);
      Show ("B", B.Number);
      Show ("C", C.First.Number);
   end;
   Title ("parameter");
   Show ("P", New_Ticket (8).Number);
   Look (New_Wallet (9).First);
   Look (New_Envelope (10).Inside);
   Title ("return");
   X := In_Return;
   X := X + Component_Returned.Number;
   X := X + In_Expression;
   Show ("X", X);
   Title ("generic");
   declare
      E : Envelope;
      W : Wallet;
   begin
      E.Inside := New_Ticket (1);
      W.First := New_Ticket (2);
      X := Envelopes.Copy (E).Inside.Number + Wallets.Copy (W).First.Number;
      Show ("X", X);
   end;
   Title ("aggregate");
   X := Wallet'(First => New_Ticket (1), Count => 5).Count;
   Show ("X", X);
   Title ("discriminant, string");
   X := New_Label (2).Length;
   X := X + New_Label (3).Text'Length;
   Show ("X", X);
   Title ("limited");
   X := New_Pass (1).Days;
   X := X + New_Pass (2).Holder.Number;
   Show ("X", X);
   Title ("class-wide");
   X := New_Permit (3).Number;
   Show ("X", X);
   Title ("conditions");
   if New_Ticket (1).Number = 2 then
      null;
   elsif New_Ticket (2).Number = 2 and then New_Wallet (3).Count = 4 then
      Show ("branch", 2);
   end if;
   X := 0;
   while New_Ticket (X).Number < 2 loop
      Show ("body", X);
      X := X + 1;
   end loop;
   loop
      exit when New_Ticket (4).Number = 4;
   end loop;
   Show ("after exit", 0);
   case New_Ticket (5).Number is
      when 5 => Show ("case", 5);
      when others => null;
   end case;
   Title ("conditional expression");
   X := (if New_Ticket (1).Number = 1 then New_Ticket (2).Number
         else New_Ticket (3).Number);
   Show ("X", X);
   X := Wallet'(if X = 2 then New_Wallet (4) else New_Wallet (5)).Count;
   Show ("X", X);
   Title ("quantified expression");
   if (for all I in 1 .. 2 => New_Ticket (I).Number > 0) then
      Show ("all", 0);
   end if;
   Title ("renaming");
   declare
      A : Integer renames New_Outer (1).Inner.Count;
      B : Integer := New_Ticket (2).Number;
   begin
      Show ("A", A);
      Show ("B", B);
   end;
   Show ("after", 0);
   Title ("iterator");
   for E of New_Roll (2) loop
      Show ("E", E.Number);
   end loop;
   for C of New_Outer (1).Text loop
      Show ("C", Character'Pos (C));
   end loop;
   Title ("recursion");
   Show ("count", Countdown (2));
   Title ("exceptions");
   begin
      X := New_Ticket (1).Number / (New_Ticket (2).Number - 2);
   exception
      when Constraint_Error => Show ("division", 0);
   end;
   begin
      declare
         A : Integer renames New_Wallet (1).Count;
      begin
         raise Failure;
      end;
   exception
      when Failure => Show ("renaming", 0);
   end;
   Title ("end");
end Selection;
