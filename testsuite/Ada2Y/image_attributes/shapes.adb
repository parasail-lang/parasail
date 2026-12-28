package body Shapes is

   function Make (X, Y : Integer) return Point is ((X, Y, Inch));

   function Circle (Radius : Integer) return Shape is
     ((True, Make (1, 2), Radius));

   package body Pairs is
      function "+" (Left, Right : Item) return Pair is ((Left, Right));
      function Text (P : Pair) return String is
        ("Pair " & P'Image & " of " & P.Left'Image);
   end Pairs;

end Shapes;
