--  T'Mod for a modular type T (RM 3.5.4(16.1))

with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
procedure Mod_Attribute is
   type Hour is mod 24;
   type Color is (Red, Amber, Green);
   type Small is range -20 .. 20;
   X : Integer := -1;
   S : Small := -5;
   C : Color := Red;
   Max : constant := 100;
begin
   Put_Line (Hour'Mod (X)'Image & Hour'Mod (S)'Image);
   Put_Line (Hour'Mod (X * 25)'Image & Hour'Mod (49)'Image);
   Put_Line (Hour'Mod (-3)'Image & Hour'Mod (Max + 1)'Image);
   Put_Line (Hour'Mod (Color'Pos (C) - 1)'Image);
   Put_Line (Unsigned_8'Mod (X)'Image & Unsigned_32'Mod (X)'Image);
   Put_Line (Unsigned_64'Mod (X)'Image & Hour'Mod (Unsigned_64'Last)'Image);
end Mod_Attribute;
