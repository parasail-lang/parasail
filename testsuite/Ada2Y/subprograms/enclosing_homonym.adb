--  Encloser.P is not the P of an outer scope, even if that fits as well
with Ada.Text_IO; use Ada.Text_IO;
procedure Enclosing_Homonym is
   procedure P (A, B, C : Integer := 1) is
   begin
      Put_Line ("outer" & A'Image & B'Image & C'Image);
   end P;
   procedure Encloser is
      procedure P (A, B : Integer := 1) is
      begin
         Put_Line ("inner" & A'Image & B'Image);
      end P;
   begin
      P (1, 2, 3);
      Encloser.P (1, 2);
      Enclosing_Homonym.P (1, 2);
   end Encloser;
begin
   Encloser;
end Enclosing_Homonym;
