with Ada.Text_IO; use Ada.Text_IO;
--  Loops over arrays with several dimensions.  GNAT leaves only the inner
--  one of its loops at "exit when X = 204".
procedure Matrices is
   type Mat is array (Positive range <>, Character range <>) of Integer;
   type Cube is array (1 .. 2, Boolean, 3 .. 5) of Integer;
   M : Mat (1 .. 2, 'a' .. 'c') := ((1, 2, 3), (4, 5, 6));
   C : constant Cube := (for I in 1 .. 2 => (for J in Boolean => (for K in 3 .. 5 => 100 * I + 10 * Boolean'Pos (J) + K)));
   E : Mat (1 .. 0, 'a' .. 'c');
   function F return Mat is (M);
   S : Integer := 0;
begin
   for X of M loop X := X * 2; end loop;
   for X of reverse M loop Put (X'Image); end loop;
   for X of C loop Put (X'Image); exit when X = 204; end loop;
   New_Line;
   for X of E loop Put_Line ("no"); end loop;
   for X of F loop S := S + X; end loop;
   for X of M when X > 6 loop Put (X'Image); end loop;
   Outer : for X of M loop
      for Y : Integer of C loop
         exit Outer when X + Y = 119;
         S := S + 1;
      end loop;
   end loop Outer;
   Put_Line (S'Image);
end Matrices;
