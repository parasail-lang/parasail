--  Types used by composites.adb

package Shapes is

   type Unit is (Inch, Cm);

   type Point is private;
   function Make (X, Y : Integer) return Point;

   type Shape (Is_Round : Boolean := False) is private;
   function Circle (Radius : Integer) return Shape;

   type Handle is limited private;

   type Table is private;

   generic
      type Item is private;
   package Pairs is
      type Pair is private;
      function "+" (Left, Right : Item) return Pair;
      function Text (P : Pair) return String;
   private
      type Pair is record
         Left, Right : Item;
      end record;
   end Pairs;

private

   type Point is record
      X, Y : Integer := 0;
      Size : Unit := Cm;
   end record;

   type Shape (Is_Round : Boolean := False) is record
      Center : Point;
      case Is_Round is
         when True =>
            Radius : Integer;
         when False =>
            Width, Height : Natural := 1;
      end case;
   end record;

   type Handle is limited record
      Number : Positive := 17;
   end record;

   type Table is array (Unit) of Point;

end Shapes;
