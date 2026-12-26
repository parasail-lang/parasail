--  Arrays with two dimensions, and arrays of arrays

with Ada.Text_IO; use Ada.Text_IO;
procedure Matrices is
   type Matrix is array (Positive range <>, Positive range <>) of Integer;
   type Row is array (1 .. 3) of Integer;
   type Table is array (Character range 'a' .. 'c') of Row;

   function "*" (A, B : Matrix) return Matrix is
      Result : Matrix (A'Range (1), B'Range (2)) :=
        (others => (others => 0));
   begin
      for I in Result'Range (1) loop
         for J in Result'Range (2) loop
            for K in A'Range (2) loop
               Result (I, J) := Result (I, J) + A (I, K) * B (K, J);
            end loop;
         end loop;
      end loop;
      return Result;
   end "*";

   function Transposed (A : Matrix) return Matrix is
   begin
      return Result : Matrix (A'Range (2), A'Range (1)) do
         for I in A'Range (1) loop
            for J in A'Range (2) loop
               Result (J, I) := A (I, J);
            end loop;
         end loop;
      end return;
   end Transposed;

   procedure Show (A : Matrix) is
   begin
      for I in A'Range (1) loop
         for J in A'Range (2) loop
            Put (A (I, J)'Image);
         end loop;
         New_Line;
      end loop;
   end Show;

   M : constant Matrix := ((1, 2, 3), (4, 5, 6));
   T : Table := ('a' => (1, 2, 3), 'b' => (others => 0), 'c' => (7, 8, 9));
begin
   Show (Transposed (M));
   Show (M * Transposed (M));
   Put_Line (M'Length (1)'Image & M'Length (2)'Image & M'Last (2)'Image);
   T ('b') (2) := 5;
   T ('a') := T ('c');
   T ('c') (1 .. 2) := T ('b') (2 .. 3);
   for C in T'Range loop
      Put (C);
      for X of T (C) loop
         Put (X'Image);
      end loop;
      New_Line;
   end loop;
   Put_Line (Boolean'Image (M = Transposed (Transposed (M))));
end Matrices;
