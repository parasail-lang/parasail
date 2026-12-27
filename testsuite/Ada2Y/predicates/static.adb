with Ada.Text_IO; use Ada.Text_IO;
procedure Static is
   type Color is (Red, Orange, Yellow, Green, Blue, Indigo, Violet);
   subtype RGB is Color with Static_Predicate => RGB = Red or RGB in Green .. Blue;
   subtype Other is Color with Static_Predicate => Other not in RGB;
   subtype Prime is Integer range 2 .. 20 with Static_Predicate => Prime in 2 | 3 | 5 | 7 | 11 | 13 | 17 | 19;
   subtype Letter is Character with Static_Predicate => Letter in 'A' .. 'Z' | 'a' .. 'z';
   subtype Small is Prime range 3 .. 12;
   N : Natural := 0;
   function Kind (C : Color) return String is
     (case C is when RGB => "rgb", when Orange .. Yellow => "warm", when others => "other");
begin
   for X in RGB loop Put (X'Image & " "); end loop; New_Line;
   for X in reverse Other loop Put (X'Image & " "); end loop; New_Line;
   for X in Prime loop Put (X'Image); end loop; New_Line;
   for X in Small loop Put (X'Image); end loop; New_Line;
   for X in Prime when X > 6 loop Put (X'Image); end loop; New_Line;
   for C in Letter loop N := N + 1; end loop; Put_Line (N'Image);
   Put_Line (Boolean'Image (for all X in Prime => X = 2 or X mod 2 = 1) & Boolean'Image (for some X in Prime => X = 4));
   for C in Color loop Put (Kind (C) & " "); end loop; New_Line;
   for C in Color loop case C is when RGB => Put ("1"); when Other => Put ("2"); end case; end loop; New_Line;
   Put_Line (RGB'First_Valid'Image & RGB'Last_Valid'Image & Other'First_Valid'Image & Prime'Last_Valid'Image & Small'First_Valid'Image & Small'Last_Valid'Image & Integer'Image (Color'Pos (Color'Last_Valid)));
end Static;
