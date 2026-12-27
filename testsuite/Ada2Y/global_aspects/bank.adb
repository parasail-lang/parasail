--  Global aspects on subprograms of a package that is declared in a subprogram
with Ada.Text_IO; use Ada.Text_IO;
procedure Bank is

   package Accounts is
      Balance : Integer := 100;
      Moves   : Natural := 0;
      Limit   : constant Integer := 1000;

      function Current return Integer is (Balance)
        with Global => in Balance;

      procedure Deposit (Amount : Integer)
        with Global => (in out Balance, Moves);

      procedure Reset
        with Global => (out Balance, Moves);

      function Room (Amount : Integer) return Boolean is (Amount <= Limit)
        with Global => null;

      procedure Anything (Amount : Integer)
        with Global => in out all;
   end Accounts;

   package body Accounts is
      procedure Deposit (Amount : Integer) is
         Before : constant Integer := Current;
      begin
         Balance := Before + Amount;
         Moves   := Moves + 1;
      end Deposit;

      procedure Reset is
      begin
         Balance := 0;
         Moves   := 0;
      end Reset;

      procedure Anything (Amount : Integer) is
      begin
         if Room (Amount) then
            Deposit (Amount);
         end if;
      end Anything;
   end Accounts;

   use Accounts;
begin
   Deposit (20);
   Put_Line (Current'Image & Moves'Image);
   Anything (5);
   Anything (5000);
   Put_Line (Current'Image & Moves'Image);
   Reset;
   Put_Line (Current'Image & Moves'Image);
end Bank;
