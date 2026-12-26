--  Functions with the same name in overloaded procedures and their blocks
with Ada.Text_IO; use Ada.Text_IO;
procedure Overloaded_Blocks is
   procedure P (X : Integer) is
      type R is record A, B : Integer := X; end record;
      function F return Integer is (1);
      V : R;
   begin
      Put_Line ("int" & F'Image & V.B'Image);
      declare
         function F return Integer is (10);
      begin
         Put_Line ("int block 1" & F'Image);
      end;
      declare
         function F return Integer is (20);
      begin
         Put_Line ("int block 2" & F'Image);
      end;
   end P;
   procedure P (X : String) is
      type R is record S : String (1 .. 3) := X; end record;
      function F return Integer is (2);
      V : R;
   begin
      Put_Line ("str" & F'Image & " " & V.S);
   end P;
begin
   P (7);
   P ("abc");
   P (8);
end Overloaded_Blocks;
