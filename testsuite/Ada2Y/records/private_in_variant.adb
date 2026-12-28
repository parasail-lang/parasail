with Ada.Text_IO; use Ada.Text_IO;
procedure Private_In_Variant is
   --  A record with discriminants and a component of a type that is private
   --  at that place
   package P is
      type Item is private;
      type Variant (Has : Boolean := False) is record
         case Has is
            when True => V : Item;
            when False => null;
         end case;
      end record;
      type Sized (N : Natural) is record
         V : Item;
      end record;
      function Value (X : Item) return Integer;
   private
      type Item is record
         N : Integer := 7;
      end record;
      function Value (X : Item) return Integer is (X.N);
   end P;
   A : P.Variant;
   B : P.Variant (True);
   C : P.Sized (3);
begin
   Put_Line (A.Has'Image & P.Value (B.V)'Image & C.N'Image
             & P.Value (C.V)'Image);
end Private_In_Variant;
