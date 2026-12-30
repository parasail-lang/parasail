--  A package within a generic package, whose private types have components of
--  private types of the generic package, and an instance made via a renaming
with Ada.Text_IO; use Ada.Text_IO;
procedure Nested_Packages is

   generic
      type Element is private;
      Initial : Element;
   package Boxes is
      type Position is private;
      type Box is tagged private;
      function Value (B : Box) return Element;

      package Stable is
         type Position is private;
         type Box (Base : not null access Boxes.Box) is tagged limited private;
         function Value (B : Box) return Element;
         function Where (B : Box) return Position;
         function Number (P : Position) return Integer;
      private
         type Position is record Outer : Boxes.Position; end record;
         type Box (Base : not null access Boxes.Box) is
           tagged limited null record;
      end Stable;
   private
      type Position is record Number : Integer := 7; end record;
      type Box is tagged record Item : Element := Initial; end record;
      function Value (B : Box) return Element is (B.Item);
   end Boxes;

   package body Boxes is
      package body Stable is
         function Value (B : Box) return Element is (B.Base.Item);
         function Where (B : Box) return Position is
            P : Position;
         begin
            return P;
         end Where;
         function Number (P : Position) return Integer is (P.Outer.Number);
      end Stable;
   end Boxes;

   generic package Crates renames Boxes;
   package Integer_Crates is new Crates (Integer, 42);

   Base : aliased Integer_Crates.Box;
   View : Integer_Crates.Stable.Box (Base'Access);
begin
   Put_Line (Base.Value'Image & View.Value'Image
             & Integer_Crates.Stable.Number (View.Where)'Image);
end Nested_Packages;
