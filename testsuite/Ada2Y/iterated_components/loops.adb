with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
--  Loops over arrays: the order for convention Fortran, RM 5.5.2 (11/3),
--  and the result of a function, which is called once
procedure Loops is
   type Cube is array (Positive range <>, Boolean range <>, Positive range <>)
     of Integer with Convention => Fortran;
   A : Cube (1 .. 2, Boolean, 5 .. 7);
   N : Natural := 0;
   Calls : Natural := 0;
   type Vec is array (1 .. 3) of Integer;
   function Get return Vec is
   begin
      Calls := Calls + 1;
      return (4, 5, 6);
   end Get;
   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   function Get_Vector return Vectors.Vector is ([7, 8]);
begin
   for K in A'Range (3) loop
      for J in A'Range (2) loop
         for I in A'Range (1) loop
            N := N + 1;
            A (I, J, K) := N;
         end loop;
      end loop;
   end loop;
   for E of A loop
      Put (E'Image);
   end loop;
   New_Line;
   for E of reverse A loop
      Put (E'Image);
   end loop;
   New_Line;
   for E of Get loop
      Put (E'Image);
   end loop;
   for E of reverse Get loop
      Put (E'Image);
   end loop;
   Put_Line (Calls'Image);
   for E of Get_Vector loop
      Put (E'Image);
   end loop;
   for E of Get_Vector loop
      Put (E'Image);
   end loop;
   New_Line;
end Loops;
