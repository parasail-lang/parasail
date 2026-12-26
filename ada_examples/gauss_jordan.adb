package body Gauss_Jordan is

   procedure Reduce (M : in out Matrix);
   --  M is a square matrix with more columns to its right.  Turn the square
   --  part into the unit matrix by operations on rows.

   procedure Reduce (M : in out Matrix) is

      procedure Swap_Rows (I, J : Positive) is
         Saved : Element;
      begin
         for Col in M'Range (2) loop
            Saved := M (I, Col);
            M (I, Col) := M (J, Col);
            M (J, Col) := Saved;
         end loop;
      end Swap_Rows;

      Pivot : Natural;
      Factor : Element;
   begin
      for I in M'Range (1) loop
         Pivot := 0;
         for Row in I .. M'Last (1) loop
            if M (Row, I) /= Zero then
               Pivot := Row;
               exit;
            end if;
         end loop;
         if Pivot = 0 then
            raise Singular with "no pivot in column" & I'Image;
         elsif Pivot /= I then
            Swap_Rows (I, Pivot);
         end if;

         Factor := M (I, I);
         for Col in I .. M'Last (2) loop
            M (I, Col) := M (I, Col) / Factor;
         end loop;
         for Row in M'Range (1) loop
            if Row /= I then
               Factor := M (Row, I);
               for Col in I .. M'Last (2) loop
                  M (Row, Col) := M (Row, Col) - Factor * M (I, Col);
               end loop;
            end if;
         end loop;
      end loop;
   end Reduce;

   function Solve (A : Matrix; B : Vector) return Vector is
      N : constant Natural := B'Length;
      M : Matrix (1 .. N, 1 .. N + 1);
   begin
      for I in 1 .. N loop
         for J in 1 .. N loop
            M (I, J) := A (A'First (1) + I - 1, A'First (2) + J - 1);
         end loop;
         M (I, N + 1) := B (B'First + I - 1);
      end loop;
      Reduce (M);
      return [for I in 1 .. N => M (I, N + 1)];
   end Solve;

   function Inverse (A : Matrix) return Matrix is
      N : constant Natural := A'Length (1);
      M : Matrix (1 .. N, 1 .. 2 * N) := (others => (others => Zero));
   begin
      for I in 1 .. N loop
         for J in 1 .. N loop
            M (I, J) := A (A'First (1) + I - 1, A'First (2) + J - 1);
         end loop;
         M (I, N + I) := One;
      end loop;
      Reduce (M);
      return Result : Matrix (1 .. N, 1 .. N) do
         for I in 1 .. N loop
            for J in 1 .. N loop
               Result (I, J) := M (I, N + J);
            end loop;
         end loop;
      end return;
   end Inverse;

end Gauss_Jordan;
