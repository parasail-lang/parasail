with Ada.Text_IO; use Ada.Text_IO;
procedure Conversions is
   --  The image of a type conversion
   type Small is range 1 .. 10;
   type Big is new Long_Integer;
   type Color is (Red, Green);
   type Paint is new Color;
   I : Integer := 4;
   F : Long_Float := 2.5;
   C : Color := Green;
begin
   Put_Line (Long_Integer (I)'Image & Long_Long_Integer (I)'Image);
   Put_Line (Long_Long_Integer (F * 1.0E6)'Image);
   Put_Line (Short_Integer (I)'Image & Natural (I)'Image);
   Put_Line (Small (I)'Image & Big (I)'Image & Integer (Big (I))'Image);
   Put_Line (Long_Float (I)'Image & ' ' & Paint (C)'Image);
   Put_Line (Long_Integer (I)'Wide_Image'Length'Image);
end Conversions;
