--  Types derived from a type with variants

with Ada.Text_IO; use Ada.Text_IO;
procedure Derived_Variants is
   type Rec (B : Boolean; L : Natural) is record
      I : Integer;
      case B is
         when True => S : String (1 .. L);
         when False => F : Float;
      end case;
   end record;
   X : Rec := (False, 3, 2, 6.0);
   package P is
      type Parent (B : Boolean := True; L : Natural := 1) is record
         I : Integer := 2;
         case B is
            when True => S : String (1 .. L) := (1 .. L => 'A');
            when False => F : Float := 5.0;
         end case;
      end record;
   end P;
   type T is new P.Parent (True, 3);
   Y : T;
begin
   Put_Line (Boolean'Image (X = (False, 3, 2, 6.0)));
   Put_Line (Boolean'Image (Y = (True, 3, 2, "AAA")));
end Derived_Variants;
