with Ada.Text_IO; use Ada.Text_IO;

--  The name of an actual subprogram, also that of the default "<>", is
--  looked up at the place of the instance (RM 12.6 (10)).  There, a
--  subprogram of the enclosing declarative part hides one that is only
--  use-visible (8.4 (11)), though the generic unit is in the same package
--  as the hidden one.

procedure Hiding_At_Instances is
   package Shop is
      type Price is record
         Amount : Integer;
      end record;

      function Name (N : Integer) return String;
      function "+" (Left, Right : Price) return Price;
      procedure Show;

      generic
         with function Name (N : Integer) return String is <>;
         with function "+" (Left, Right : Price) return Price is <>;
         with procedure Show is <>;
      package Plain is
         procedure Print;
      end Plain;

      generic
         with function Name (N : Integer) return String is <>
           with Pre => N > 0;
         with function "+" (Left, Right : Price) return Price is <>
           with Pre => Left.Amount > 0;
         with procedure Show is <>
           with Pre => True;
      package Checked is
         procedure Print;
      end Checked;
   end Shop;

   use Shop;

   package body Shop is
      function Name (N : Integer) return String is ("wrong name");
      function "+" (Left, Right : Price) return Price is ((Amount => -1));

      procedure Show is
      begin
         Put_Line ("wrong Show");
      end Show;

      package body Plain is
         procedure Print is
         begin
            Put_Line (Name (1));
            Put_Line (Price'((Amount => 1) + (Amount => 2)).Amount'Image);
            Show;
         end Print;
      end Plain;

      package body Checked is
         procedure Print is
         begin
            Put_Line (Name (1));
            Put_Line (Price'((Amount => 1) + (Amount => 2)).Amount'Image);
            Show;
         end Print;
      end Checked;
   end Shop;

   function Name (N : Integer) return String is ("right name");

   function "+" (Left, Right : Price) return Price is
     ((Amount => Left.Amount + Right.Amount));

   procedure Show is
   begin
      Put_Line ("right Show");
   end Show;

   package Plain_1 is new Plain;
   package Plain_2 is new Plain (Name, "+", Show);
   package Checked_1 is new Checked;
   package Checked_2 is new Checked (Name, "+", Show);
begin
   Plain_1.Print;
   Plain_2.Print;
   Checked_1.Print;
   Checked_2.Print;
end Hiding_At_Instances;
