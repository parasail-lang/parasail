--  Nonreturning formal subprograms and confirming aspects (AI22-0090-1,
--  AI22-0093-1).  GNAT does not have them yet.
with Ada.Text_IO; use Ada.Text_IO;
procedure Formals is
   generic
      with procedure Action with No_Return;
   procedure Twice with No_Return;
   procedure Twice is
   begin
      Put_Line ("first");
      begin
         Action;
      exception
         when Program_Error => Put_Line ("second");
      end;
      Action;
   end Twice;

   procedure Halt with No_Return;
   procedure Halt is
   begin
      Put_Line ("Halt");
   end Halt;

   procedure Inst is new Twice (Halt) with No_Return;
begin
   Inst;
exception
   when Program_Error => Put_Line ("done");
end Formals;
