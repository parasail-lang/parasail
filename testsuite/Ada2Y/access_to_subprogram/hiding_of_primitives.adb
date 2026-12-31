with Ada.Text_IO; use Ada.Text_IO;

--  Primitive functions of tagged types, and functions that hide them.  A
--  prefixed view denotes the primitive function all the same (RM 4.1.3), and
--  so does a dispatching call within the package.

procedure Hiding_Of_Primitives is
   package Boats is
      type Boat is tagged record
         Size : Integer := 1;
      end record;

      function Grow (B : Boat) return Boat;
      function Name (B : Boat) return String;
      procedure Show (B : Boat'Class);
   end Boats;

   package body Boats is
      function Grow (B : Boat) return Boat is ((Size => B.Size + 1));
      function Name (B : Boat) return String is ("boat");

      procedure Show (B : Boat'Class) is
      begin
         Put_Line (Name (B) & Grow (B).Size'Image & B.Grow.Size'Image);
      end Show;
   end Boats;

   package Ferries is
      type Ferry is new Boats.Boat with null record;
      function Grow (B : Ferry) return Ferry is ((Size => B.Size + 10));
      function Name (B : Ferry) return String is ("ferry");
   end Ferries;

   use Boats;

   function Name (B : Boat) return String is ("local");
   function Grow (B : Boat) return Boat is ((Size => 0));

   B : Boat;
   F : Ferries.Ferry;
begin
   Show (B);
   Show (F);
   Put_Line (Name (B) & Grow (B).Size'Image);
   Put_Line (B.Name & B.Grow.Size'Image);
   Put_Line (Boats.Name (B) & Boats.Grow (B).Size'Image);
   Put_Line (Ferries.Name (F) & F.Grow.Size'Image);
   Put_Line (Boats.Name (Boat'Class (F)));
end Hiding_Of_Primitives;
