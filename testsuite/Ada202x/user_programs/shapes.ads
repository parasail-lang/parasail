--  A small class hierarchy

package Shapes is

   type Shape is abstract tagged record
      X, Y : Integer := 0;
   end record;

   function Area (S : Shape) return Float is abstract;
   function Name (S : Shape) return String;
   procedure Move (S : in out Shape; DX, DY : Integer);
   procedure Describe (S : Shape'Class);

   type Circle is new Shape with record
      Radius : Float;
   end record;

   overriding function Area (S : Circle) return Float;
   overriding function Name (S : Circle) return String;

   type Rectangle is new Shape with record
      Width, Height : Float;
   end record;

   overriding function Area (S : Rectangle) return Float;
   overriding function Name (S : Rectangle) return String;

   type Square is new Rectangle with null record;

   overriding function Name (S : Square) return String;
   overriding procedure Move (S : in out Square; DX, DY : Integer);

   function Make_Square (Side : Float) return Square;

end Shapes;
