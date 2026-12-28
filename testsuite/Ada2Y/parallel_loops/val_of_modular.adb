with Ada.Text_IO; use Ada.Text_IO;
procedure Val_Of_Modular is
   type Mod_8 is mod 8;
   type M2 is new Mod_8;
   type Color is (Red, Green, Blue);
   type Small is range 0 .. 5;
   M : Mod_8 := 3; N : M2 := 2;
begin
   Put_Line (Integer'Val (M)'Image);
   Put_Line (Integer'Val (Mod_8'(4))'Image);
   Put_Line (Color'Val (N)'Image);
   Put_Line (Small'Val (N + 1)'Image);
   Put_Line (Mod_8'Val (N + 1)'Image);
   Put_Line (M2'Val (N)'Image);
   Put_Line (Color'Val (M)'Image);
exception when Constraint_Error => Put_Line ("CE");
end Val_Of_Modular;
