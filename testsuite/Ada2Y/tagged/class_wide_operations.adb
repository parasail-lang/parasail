--  S.Moved (...) calls an operation of the class of an ancestor type, which is
--  declared in another library package.
with Ada.Text_IO; use Ada.Text_IO;
with Shapes.Squares;
procedure Class_Wide_Operations is
   type Holder is tagged record
      Inner : Shapes.Squares.Square;
   end record;

   S : Shapes.Shape;
   Q : aliased Shapes.Squares.Square;
   H : Holder;
   P : constant access Shapes.Squares.Square := Q'Access;
begin
   Put_Line (Integer'Image (S.Moved (1)));
   Put_Line (Integer'Image (Q.Moved (2)));
   Put_Line (Integer'Image (Q.Moved (By => 3)));
   Put_Line (Integer'Image (H.Inner.Moved (4)));
   Put_Line (Integer'Image (P.Moved (5)));
   Put_Line (Integer'Image (Shapes.Moved (Q, 6)));
   Put_Line (Integer'Image (Q.Size));
end Class_Wide_Operations;
