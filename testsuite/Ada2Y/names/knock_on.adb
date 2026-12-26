--  An unknown type does not lead to messages about the uses of the objects,
--  subprograms and types that are declared with it

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
procedure Knock_On is
   package Vectors is new Ada.Containers.Vectors (Positive, Integr);
   V : Vectors.Vector;
   Count : Natral := 0;
   type Point is record
      X, Y : Flaot;
   end record;
   P : Point;
   procedure Show (N : Intger) is
   begin
      Put_Line (Integer'Image (N + 1));
   end Show;
begin
   Count := Count + 1;
   V.Append (3);
   for E of V loop
      Put_Line (E'Image);
   end loop;
   Show (Count);
   if P.X > P.Y then
      Put_Line (Float'Image (P.X * 2.0));
   end if;
   Undeclared := 1;
   Undeclared := Undeclared + 1;
end Knock_On;
