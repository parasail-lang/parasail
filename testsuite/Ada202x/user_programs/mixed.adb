--  Vectors of class-wide values, and of accesses to them

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Shapes; use Shapes;

procedure Mixed is
   package Shape_Vectors is new Ada.Containers.Indefinite_Vectors
     (Positive, Shape'Class);
   type Shape_Access is access all Shape'Class;
   package Access_Vectors is new Ada.Containers.Vectors
     (Natural, Shape_Access);

   All_Shapes : Shape_Vectors.Vector;
   Accesses   : Access_Vectors.Vector;
   Total      : Float := 0.0;
   C          : aliased Circle := (5, 5, 1.0);
begin
   All_Shapes.Append (C);
   All_Shapes.Append (Rectangle'(1, 2, 3.0, 4.0));
   All_Shapes.Append (Make_Square (2.0));
   for S of All_Shapes loop
      S.Move (1, 1);
      S.Describe;
      Total := Total + S.Area;
   end loop;
   Put_Line (Integer'Image (Integer (Total)));

   Accesses.Append (C'Unchecked_Access);
   Accesses.Append (new Square'(Make_Square (3.0)));
   for A of Accesses loop
      A.Move (100, 0);
      A.all.Describe;
   end loop;
   Put_Line (Integer'Image (C.X));
end Mixed;
