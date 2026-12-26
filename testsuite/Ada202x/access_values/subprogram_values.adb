with Ada.Text_IO; use Ada.Text_IO;
procedure Subprogram_Values is
   type Fn is access function (X : Integer) return Integer;
   Base : Integer := 5;
   function Add (X : Integer) return Integer is (Base + X);
   F : Fn := Add'Access;
   N : Integer := Integer'Max (F (4), 1);
   type Tab is array (1 .. 2) of Fn;
   T : Tab := (Add'Access, null);
begin
   Put_Line (N'Image);
   N := T (1) (6); Put_Line (N'Image);
   if T (2) = null then Put_Line ("null"); end if;
end Subprogram_Values;
