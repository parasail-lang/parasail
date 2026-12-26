--  Names that are not declared.  Similar names that could be meant are
--  suggested, or the package that is not visible.  Each name is reported once,
--  and other errors that are only its consequence are left out.
with Ada.Text_IO;
with Ada.Containers.Vectors;
procedure Unknown_Names is
   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   type Account is record
      Owner : Character := 'x';
      Balance : Integer := 0;
   end record;
   Savings : Account;
   History : Vectors.Vector;

   procedure Deposit (To : in out Account; Amount : Intger) is
   begin
      To.Balence := To.Balance + Amount;
      Histroy.Append (Amount);
   end Deposit;
begin
   Deposit (Savigns, 100);
   Deposit (Savings, Amuont => 50);
   Put_Line (Savings.Balance'Image);
   Ada.Text_IO.Put_Lin ("done");
   for Item of History loop
      Ada.Text_IO.Put (Itme'Image);
   end loop;
end Unknown_Names;
