--  The subtypes of Big_Integer and Big_Real that have predicates
with Ada.Numerics.Big_Numbers.Big_Integers;
use Ada.Numerics.Big_Numbers.Big_Integers;
with Ada.Numerics.Big_Numbers.Big_Reals;
use Ada.Numerics.Big_Numbers.Big_Reals;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Exceptions; use Ada.Exceptions;
procedure Predicates is
   Zero : constant Big_Integer := 0;
   P : Big_Positive := 1;
   N : Big_Natural := 0;
   Unset : Big_Integer;
begin
   Put_Line (Boolean'Image (Zero in Big_Positive) &
             Boolean'Image (Zero in Big_Natural) &
             Boolean'Image (Zero in Valid_Big_Integer) &
             Boolean'Image (Unset in Valid_Big_Integer));
   begin
      P := Zero;
      Put_Line ("bad" & P'Image);
   exception
      when E : others => Put_Line (Exception_Name (E));
   end;
   begin
      N := Zero - 1;
      Put_Line ("bad" & N'Image);
   exception
      when E : others => Put_Line (Exception_Name (E));
   end;
   begin
      N := Unset + 1;
      Put_Line ("bad" & N'Image);
   exception
      when E : others => Put_Line (Exception_Name (E));
   end;
   declare
      V : Valid_Big_Real;
   begin
      Put_Line ("bad" & V'Image);
   end;
exception
   when E : others => Put_Line (Exception_Name (E));
end Predicates;
