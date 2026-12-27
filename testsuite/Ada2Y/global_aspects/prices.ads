--  Constants whose values depend on variables declared before them
package Prices is
   type List is array (1 .. 3) of Integer;
   type Pair is record
      Low, High : Integer;
   end record;

   Stock : Integer := 10;
   First : constant Integer := Stock;
   Next  : constant Integer := First + 1;
   All_Prices : constant List := (12, 11, Stock);
   Bounds     : constant Pair := (Low => Stock, High => Next);
   Title      : constant String := "stock" & Stock'Image;
end Prices;
