with Ada.Text_IO; use Ada.Text_IO;
--  Operators of a block hide those of the package where the type of the
--  operands is declared, with or without a use clause (RM 8.3, 8.4 (11))

procedure Hiding_Of_Operators is
   package Shop is
      type Price is record
         Amount : Integer;
      end record;
      function "+" (Left, Right : Price) return Price is ((Amount => -1));
      function "=" (Left, Right : Price) return Boolean is (False);
      function "-" (Right : Price) return Price is ((Amount => -1));
   end Shop;
   use Shop;

   X : constant Price := (Amount => 1);
begin
   declare
      function "+" (Left, Right : Price) return Price is
        ((Amount => Left.Amount + Right.Amount));
      function "=" (Left, Right : Price) return Boolean is (True);
      function "-" (Right : Price) return Price is ((Amount => 7));
   begin
      Put_Line (Price'(X + X).Amount'Image);
      Put_Line (Boolean'(X = X)'Image);
      Put_Line (Price'(-X).Amount'Image);
      Put_Line (Price'("+" (X, X)).Amount'Image);
   end;
   Put_Line (Price'(X + X).Amount'Image);
end Hiding_Of_Operators;
