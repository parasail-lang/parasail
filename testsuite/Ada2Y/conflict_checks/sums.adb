--  Parallel constructs that satisfy the conflict check policies
with Ada.Text_IO; use Ada.Text_IO;
procedure Sums is
   type Row is array (1 .. 10) of Integer;
   type Matrix is array (1 .. 10, 1 .. 5) of Integer;

   protected Total with Nonblocking is
      procedure Add (N : Integer);
      function Value return Integer;
   private
      Sum : Integer := 0;
   end Total;
   protected body Total is
      procedure Add (N : Integer) is
      begin
         Sum := Sum + N;
      end Add;
      function Value return Integer is (Sum);
   end Total;

   Squares : Row := (others => 0);
   Table   : Matrix;
   Rows    : Row := (others => 0);

   procedure Fill (Factor : Integer) is
   begin
      parallel for I in Table'Range loop
         for J in Table'Range (2) loop
            Table (I, J) := Factor * I + J;
            Rows (I) := Rows (I) + Table (I, J);
         end loop;
      end loop;
   end Fill;

   procedure Halves is
      pragma Conflict_Check_Policy
        (No_Tasking_Conflict_Checks, Known_Parallel_Conflict_Checks);
      Low, High : Integer := 0;
      Middle : Integer := 5;
   begin
      parallel do
         for I in 1 .. Middle loop
            Low := Low + Squares (I);
         end loop;
      and
         for I in Middle + 1 .. 10 loop
            High := High + Squares (I);
         end loop;
      end do;
      Put_Line ("halves" & Integer'Image (Low) & Integer'Image (High));
   end Halves;
begin
   parallel for I in Squares'Range loop
      Squares (I) := I * I;
      Total.Add (I);
   end loop;
   Put_Line ("total" & Integer'Image (Total.Value));
   Halves;
   Fill (10);
   parallel for R of Rows loop
      R := R - 1;
   end loop;
   Put_Line ("rows" & Integer'Image (Rows (1)) & Integer'Image (Rows (10)));
end Sums;
