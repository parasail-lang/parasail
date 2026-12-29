--  A parallel loop uses the iterator object that it is given, which can be a
--  constant
pragma Conflict_Check_Policy (No_Conflict_Checks);
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;

procedure Named_Iterator is
   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   use Vectors, Vectors.Vector_Iterator_Interfaces;

   A       : Vector := [1, 2, 3, 4, 5];
   Results : array (1 .. 5) of Integer := [others => 0];
begin
   declare
      I : Parallel_Reversible_Iterator'Class := A.Iterate;
      K : constant Parallel_Reversible_Iterator'Class := A.Iterate;
   begin
      parallel for C in I loop
         Results (To_Index (C)) := A (C);
      end loop;
      Put_Line (Results'Image);
      parallel for C in K loop
         Results (To_Index (C)) := 2 * A (C);
      end loop;
      Put_Line (Results'Image);
   end;
end Named_Iterator;
