--  Calls of local functions by another name, in a body with a handler.
--  They need the variables of the enclosing subprogram.
with Ada.Text_IO; use Ada.Text_IO;
procedure Renamed_In_Handled_Body is
   Num : Integer := 0;
   function Next return Integer is
   begin
      Num := Num + 1;
      return Num;
   end Next;

   generic
      with function Value return Integer;
   package Holders is
      Held : Integer := Value;
   end Holders;

   generic
      with function Value return Integer;
   procedure Print;
   procedure Print is
   begin
      Put_Line (Value'Image & " in a procedure");
   end Print;
begin
   declare
      function Renamed return Integer renames Next;
      X : Integer := Renamed;
   begin
      Put_Line (X'Image & " by a renaming");
   end;
   declare
      package Inst is new Holders (Next);
      procedure Print_Next is new Print (Next);
   begin
      Put_Line (Inst.Held'Image & " in an instance");
      Print_Next;
   end;
   begin
      declare
         package Inst is new Holders (Next);
      begin
         Put_Line (Inst.Held'Image & " in a nested block");
      end;
   exception
      when Constraint_Error => Put_Line ("wrong");
   end;
   Put_Line (Num'Image & " calls");
exception
   when Program_Error => Put_Line ("wrong");
end Renamed_In_Handled_Body;
