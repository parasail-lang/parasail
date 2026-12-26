with Ada.Text_IO; use Ada.Text_IO;

package body Shapes is

   function Name (S : Shape) return String is ("shape");

   procedure Move (S : in out Shape; DX, DY : Integer) is
   begin
      S.X := S.X + DX;
      S.Y := S.Y + DY;
   end Move;

   procedure Describe (S : Shape'Class) is
   begin
      Put_Line
        (Name (S) & " at" & Integer'Image (S.X) & Integer'Image (S.Y)
         & " has area" & Integer'Image (Integer (S.Area)));
   end Describe;

   function Area (S : Circle) return Float is (3.0 * S.Radius ** 2);
   function Name (S : Circle) return String is ("circle");

   function Area (S : Rectangle) return Float is (S.Width * S.Height);
   function Name (S : Rectangle) return String is ("rectangle");

   function Name (S : Square) return String is
     ("square " & Rectangle (S).Name);

   procedure Move (S : in out Square; DX, DY : Integer) is
   begin
      Shape (S).Move (2 * DX, 2 * DY);
   end Move;

   function Make_Square (Side : Float) return Square is
     (Square'(X => 0, Y => 0, Width => Side, Height => Side));

end Shapes;
