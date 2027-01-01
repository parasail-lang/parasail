--  An operator of the user in an exponent, and a negative zero, are not folded
with Ada.Text_IO; use Ada.Text_IO;
procedure User_Operators is
   function "+" (X, Y : Integer) return Integer renames Standard."*";
   function "-" (X, Y : Integer) return Integer is (X * Y + 1);

   function Negative_Zero return Float is
   begin
      return -0.0;
   end Negative_Zero;

   F : Float := Float'(2.0) ** (3 + 1);    --  8.0
   G : Float := 2.0 ** (3 - 1);            --  8.0, as "+" multiplies
   B : Boolean := Float'(2.0) ** (3 + 1) = 8.0;
   Z : constant := -0.0;
begin
   Put_Line (F'Image & G'Image & B'Image);
   Put_Line (Negative_Zero'Image);
   Put_Line (Boolean'Image (Negative_Zero = Z));
end User_Operators;
