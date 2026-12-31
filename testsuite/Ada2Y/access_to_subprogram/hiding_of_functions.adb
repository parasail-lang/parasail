with Ada.Text_IO; use Ada.Text_IO;
--  A function that is directly visible hides one with the same profile in
--  the package where the type of the result is declared (RM 8.3)

procedure Hiding_Of_Functions is
   package Shop is
      type Price is record
         Amount : Integer;
      end record;
      function Plus (Left : Integer) return Price;
      function Two (Left : Integer) return Integer;
   end Shop;
   package body Shop is
      function Plus (Left : Integer) return Price is
      begin
         Put_Line ("Shop.Plus");
         return (Amount => -1);
      end Plus;
      function Two (Left : Integer) return Integer is
      begin
         Put_Line ("Shop.Two");
         return 1;
      end Two;
   end Shop;
   function Plus (Left : Integer) return Shop.Price is
   begin
      Put_Line ("Hiding_Of_Functions.Plus");
      return (Amount => 2);
   end Plus;
   function Two (Left : Integer) return Integer is
   begin
      Put_Line ("Hiding_Of_Functions.Two");
      return 1;
   end Two;
   Z : Shop.Price;
   I : Integer;
begin
   Z := Plus (1);
   Z := Shop.Plus (1);
   I := Two (1);
   I := Shop.Two (1);
end Hiding_Of_Functions;
