with Ada.Text_IO; use Ada.Text_IO;
with States; use States;
procedure With_Statements is
   --  The body of States has statements, so that its tasks are activated
   --  before them
   N : Integer := 0;
   task type T;
   task body T is
   begin
      Box.Put (43);
   end T;
begin
   Put_Line (Box.Get'Image);
   declare
      X : T;
   begin
      null;
   end;
   begin
      Asker.Ask (N);
   exception
      when Constraint_Error =>
         Put_Line ("Constraint_Error");
   end;
   Asker.Ask (N);
   Put_Line (N'Image & Box.Get'Image);
   Put_Line (Endless'Terminated'Image);
   abort Endless;
   while not Endless'Terminated loop
      delay 0.01;
   end loop;
   Put_Line (Endless'Terminated'Image);
end With_Statements;
