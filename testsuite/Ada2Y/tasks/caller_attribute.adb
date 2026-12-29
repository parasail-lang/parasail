--  The attribute Caller, whose type is private (RM C.7.1)
with Ada.Task_Identification; use Ada.Task_Identification; with Ada.Text_IO;
procedure Caller_Attribute is
   task type T is entry E (I : Task_Id); end T;
   task body T is
   begin
      accept E (I : Task_Id) do
         if I /= E'Caller then Ada.Text_IO.Put_Line ("bad"); else Ada.Text_IO.Put_Line ("good"); end if;
      end E;
   end T;
   X : T;
begin
   X.E (Current_Task);
end Caller_Attribute;
