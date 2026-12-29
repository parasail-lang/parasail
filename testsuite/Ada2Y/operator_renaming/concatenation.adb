--  Renaming of "&"
with Ada.Text_IO; use Ada.Text_IO;
procedure Concatenation is
   function Cat (L, R : Character) return String renames "&";
   function Cat (L : Character; R : String) return String renames "&";
   function "&" (L, R : String) return String renames Standard."&";
   function Cat (L : String; R : Character) return String renames "&";
   type A is array (Positive range <>) of Integer;
   function Cat (L, R : A) return A renames "&";
   X : A := Cat (A'(1, 2), A'(1 => 3));
begin
   Put_Line (Cat ('a', 'b') & Cat ('a', "b"));
   Put_Line (Cat ("a", 'b') & Integer'Image (X'Length));
end Concatenation;
