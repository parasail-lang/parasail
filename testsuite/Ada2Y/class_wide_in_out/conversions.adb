--  The actual parameter is a conversion to a class-wide type
with Ada.Text_IO; use Ada.Text_IO;
with Shapes; use Shapes;
procedure Conversions is
   A, B : Shape;
   C : Circle;
   W : Shape'Class := Shape'Class (C);
   procedure Put_In (S : in out Shape'Class; V : Shape'Class) is
   begin
      S := V;
   end Put_In;
begin
   Set (B, 5);
   Put_In (Shape'Class (A), B);
   Put_Line (Image (A));
   Set (C, 7);
   Put_In (Shape'Class (W), C);
   Put_Line (Image (W));
   A := Shape (W);
   Put_Line (Image (A) & " " & Boolean'Image (Shape'Class (A) in Circle'Class));
end Conversions;
