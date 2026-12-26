--  Misspelled names of library units.  Nothing else is checked then.

with Ada.Text_Oi; use Ada.Text_IO;
with Ada.Contaners.Vectors;
with Interfaces.C.String;
with No_Such_Unit;
procedure Library_Units is
begin
   Put_Line (Undeclared);
end Library_Units;
