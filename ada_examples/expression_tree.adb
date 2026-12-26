--  Use package Expressions to differentiate a polynomial

with Ada.Text_IO; use Ada.Text_IO;
with Expressions; use Expressions;
procedure Expression_Tree is
   package Float_IO is new Ada.Text_IO.Float_IO (Float);

   X : constant Expression := Variable;

   function Number (N : Float) return Expression renames Constant_Value;

   Poly : constant Expression :=
     Number (2.0) * X * X * X - Number (5.0) * X + Number (7.0);
   Slope : constant Expression := Poly.Derivative;
begin
   Put_Line ("P (X)  = " & Poly.Image);
   Put_Line ("P'(X)  = " & Slope.Image);
   for I in 0 .. 3 loop
      Put ("X =" & I'Image & ": P =");
      Float_IO.Put (Poly.Value (Float (I)), Fore => 4, Aft => 1, Exp => 0);
      Put (", P' =");
      Float_IO.Put (Slope.Value (Float (I)), Fore => 4, Aft => 1, Exp => 0);
      New_Line;
   end loop;
end Expression_Tree;
