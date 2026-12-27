--  Global and Global'Class on types, dispatching operations and generic units
package Kinds
  with Global => in out synchronized
is

   Drawn : Natural := 0;

   type Shape is tagged record
      Side : Natural;
   end record;

   procedure Draw (S : Shape)
     with Global       => in out Drawn,
          Global'Class => in out all;

   type Square is new Shape with null record;

   overriding procedure Draw (S : Square)
     with Global => in out Drawn;

   procedure Draw_All (S : Shape'Class)
     with Global => in out all;

   type Reader is access function return Natural
     with Global => in all;

   function Total_Drawn return Natural is (Drawn)
     with Global => in Drawn;

   function Read (R : Reader) return Natural is (R.all)
     with Global => in all;

   generic
      type Item is private;
      with function "+" (L, R : Item) return Item is <>;
   function Twice (X : Item) return Item
     with Global => null;

end Kinds;
