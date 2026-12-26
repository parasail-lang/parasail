--  Elementary functions and a matrix product

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Numerics.Elementary_Functions;
use Ada.Numerics.Elementary_Functions;

procedure Numerics is
   package Float_IO is new Ada.Text_IO.Float_IO (Float);
   use Float_IO;

   type Matrix is array (Positive range <>, Positive range <>) of Float;

   function "*" (Left, Right : Matrix) return Matrix is
      Result : Matrix (Left'Range (1), Right'Range (2)) :=
        (others => (others => 0.0));
   begin
      for I in Result'Range (1) loop
         for J in Result'Range (2) loop
            for K in Left'Range (2) loop
               Result (I, J) := Result (I, J) + Left (I, K) * Right (K, J);
            end loop;
         end loop;
      end loop;
      return Result;
   end "*";

   Angle : constant Float := Ada.Numerics.Pi / 6.0;
   Turn : constant Matrix :=
     ((Cos (Angle), -Sin (Angle)), (Sin (Angle), Cos (Angle)));
   Total : Matrix := Turn;

begin
   Put (Sqrt (2.0), Fore => 1, Aft => 4, Exp => 0);
   Put (Exp (Log (5.0)), 3, 3, 0);
   Put (2.0 ** 0.5, 3, 3, 0);
   Put (Arctan (1.0) * 4.0, 3, 4, 0);
   New_Line;
   for I in 1 .. 2 loop
      Total := Total * Turn;
   end loop;
   for I in Total'Range (1) loop
      for J in Total'Range (2) loop
         Put (abs Total (I, J), 3, 3, 0);
      end loop;
   end loop;
   New_Line;
   begin
      Put (Sqrt (-1.0));
   exception
      when Ada.Numerics.Argument_Error => Put_Line ("argument error");
   end;
end Numerics;
