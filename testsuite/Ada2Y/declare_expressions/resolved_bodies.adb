--  Operands of an operator that are composite expressions, whose parts can
--  only be of type Boolean
with Ada.Text_IO; use Ada.Text_IO;
procedure Resolved_Bodies is
   Y : Boolean := True;
   A : Boolean := not (if Y then Y and then Y else Y or else Y);
   B : Boolean := not (case Y is when True   => Y and then Y,
                                 when others => Y or else Y);
   C : Boolean := (declare X : constant Boolean := Y; begin X and then Y) and Y;
   D : Boolean := not (declare X : constant Boolean := Y; begin X in False | Y);
begin
   Put_Line (A'Image & B'Image & C'Image & D'Image);
end Resolved_Bodies;
