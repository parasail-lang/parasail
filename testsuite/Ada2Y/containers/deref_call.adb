--  Implicit dereferences of the results of calls, RM 4.1.5, with and without
--  parameters
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Holders;
with Ada.Containers.Indefinite_Vectors;
procedure Deref_Call is
   package Shapes is
      type Shape is tagged record
         Size : Integer;
      end record;
      function Area (S : Shape) return Integer is (S.Size * S.Size);
      function Scaled (S : Shape; By : Integer) return Integer is
        (S.Size * By);
      procedure Grow (S : in out Shape; By : Integer := 1);
      type Square is new Shape with null record;
      overriding function Area (S : Square) return Integer is (-S.Size);
      type Pair is record
         Left, Right : Integer;
      end record;
      type Pair_Array is array (Positive range <>) of Pair;
   end Shapes;
   package body Shapes is
      procedure Grow (S : in out Shape; By : Integer := 1) is
      begin
         S.Size := S.Size + By;
      end Grow;
   end Shapes;
   use Shapes;
   package Holders is new Ada.Containers.Indefinite_Holders (Shape'Class);
   package Pairs is new Ada.Containers.Indefinite_Holders (Pair);
   package Arrays is new Ada.Containers.Indefinite_Holders (Pair_Array);
   package Lists is new Ada.Containers.Indefinite_Vectors
     (Positive, Shape'Class);

   type Keeper is tagged record
      Kept : Holders.Holder := Holders.To_Holder (Square'(Size => 9));
   end record;

   H : Holders.Holder := Holders.To_Holder (Square'(Size => 5));
   P : Pairs.Holder := Pairs.To_Holder ((1, 2));
   A : Arrays.Holder := Arrays.To_Holder ([(1, 2), (3, 4)]);
   L : Lists.Vector;
   K : Keeper;

   function Doubled (S : Shape'Class) return Integer is (S.Size * 2);
   procedure Show (P : Pair) is
   begin
      Put_Line ("(" & P.Left'Image & "," & P.Right'Image & ")");
   end Show;
begin
   L.Append (Square'(Size => 7));

   --  A reference as a parameter, and a function with the object in ()
   Put_Line (Doubled (H.Constant_Reference)'Image
     & Doubled (Holders.Constant_Reference (H))'Image
     & Holders.Reference (H).Element.Size'Image);
   Show (Pairs.Constant_Reference (P));

   --  Components
   Put_Line (H.Constant_Reference.Size'Image & H.Reference.Size'Image);
   Put_Line (P.Constant_Reference.Left'Image & P.Reference.Right'Image);
   Put_Line (Holders.Constant_Reference (H).Size'Image
     & K.Kept.Constant_Reference.Size'Image);
   Put_Line (A.Constant_Reference (2).Left'Image
     & A.Reference (1).Right'Image);
   Put_Line (A.Constant_Reference'Length'Image
     & A.Constant_Reference.Element'Last'Image);
   H.Reference.Size := 4;
   P.Reference.Right := P.Reference.Right + 10;
   A.Reference (2).Left := 33;
   K.Kept.Reference.Size := 8;
   Put_Line (Integer'Image (H.Element.Size) & Integer'Image (P.Element.Right)
     & Integer'Image (A.Element (2).Left)
     & Integer'Image (K.Kept.Element.Size));

   --  Prefixed calls
   Put_Line (Integer'Image (H.Constant_Reference.Area)
     & Integer'Image (H.Reference.Area)
     & Integer'Image (H.Reference.Scaled (3))
     & Integer'Image (L.Constant_Reference (1).Area)
     & Integer'Image (L (1).Area)
     & Integer'Image (L.Reference (1).Scaled (3)));
   H.Reference.Grow;
   H.Reference.Grow (By => 10);
   L.Reference (1).Grow;
   L (1).Grow (20);
   Put_Line (Integer'Image (H.Element.Size) & Integer'Image (L (1).Size));

   --  Assignment
   P.Reference := (5, 6);
   Put_Line (Integer'Image (P.Element.Left));

   --  Objects of a reference type
   declare
      R : constant Holders.Reference_Type := H.Reference;
   begin
      R.Size := 2;
      R.Grow (4);
      Put_Line (R.Size'Image & Integer'Image (R.Area)
        & Integer'Image (R.Scaled (2)));
   end;
end Deref_Call;
