--  Static predicates of an integer type of the user, as choices
with Ada.Text_IO; use Ada.Text_IO;
procedure Static_Integers is
   type Small is range 1 .. 4;
   subtype Even is Small with Static_Predicate => Even in 2 | 4;
   subtype Low is Small with Static_Predicate => Low < 3;
   type Numbers is array (Small range <>) of Integer;

   procedure Show (List : Numbers) is
   begin
      for E of List loop
         Put (E'Image);
      end loop;
      New_Line;
   end Show;

   function Next (I : Integer) return Integer is (I + 1);
begin
   Show ((Even => 5, 1 | 3 => 6));
   Show ((Even | 1 | 3 => Next (6)));
   Show ((Low => 1, 3 .. 4 => 2));
   Show ((for I in Even | 1 | 3 => 10 * Integer (I)));
   for I in Small loop
      case I is
         when Even   => Put_Line (I'Image & " is even");
         when others => Put_Line (I'Image & " is odd");
      end case;
   end loop;
end Static_Integers;
