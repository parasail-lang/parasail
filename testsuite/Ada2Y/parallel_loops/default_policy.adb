with Ada.Text_IO; use Ada.Text_IO;
procedure Default_Policy is
   --  None of this is a conflict under the default policy (RM 9.10.1): the
   --  elements are those of the iteration or the chunk
   A : array (1 .. 3) of Integer := (others => 0);
   T : array (1 .. 3) of Integer := (others => 0);
   I2 : Integer;
begin
   parallel for X of A when X < 3 loop
      X := X + 1;
   end loop;
   parallel (2) for X of A when X < 3 loop
      X := X + 1;
   end loop;
   parallel (C in 1 .. 3) for X of A when X < 3 loop
      T (C) := T (C) + X;
   end loop;
   parallel (C in 1 .. 3) for I in A'Range when A (I) < 3 loop
      T (C) := T (C) + A (I);
   end loop;
   I2 := A'Parallel_Reduce ("+", 0);
   I2 := [parallel for X of A => X]'Reduce ("+", 0);
   I2 := [parallel (3) for X of A when X > 2 => X]'Reduce ("+", 0);
   I2 := [parallel for I in A'Range => A (I)]'Reduce ("+", 0);
   Put_Line (I2'Image);
   for X of A (1 .. 2) loop
      Put (X'Image);
   end loop;
   for X of T loop
      Put (X'Image);
   end loop;
   New_Line;
end Default_Policy;
