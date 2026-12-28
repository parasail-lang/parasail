--  An image attribute as the prefix of another name.  GNAT rejects this.

with Ada.Text_IO; use Ada.Text_IO;
procedure Indexed is
   X : Integer := 345;
   W : constant Wide_Character :=
     Wide_Character'Val (16#3B1#)'Wide_Image (2);
begin
   Put_Line (X'Image (2) & X'Image (2 .. 3));
   Put_Line (X'Wide_Image (1 .. 2)'Length'Image);
   Put_Line (Wide_Character'Pos (W)'Image);
   Put_Line (W'Image);
end Indexed;
