--  Find all ways of placing N queens on a board so that none attacks another.
--  Compare with examples/n_queens.psl.

with Ada.Text_IO; use Ada.Text_IO;
procedure N_Queens is

   generic
      N : Positive;
      with procedure Report (Row_Of : String);
   procedure Solve;
   --  Call Report for each solution.  Row_Of has one digit for each column.

   procedure Solve is
      subtype Row is Positive range 1 .. N;
      subtype Column is Positive range 1 .. N;
      subtype Sum is Positive range 2 .. 2 * N;  --  Diagonals this way: /
      subtype Difference is Integer range 1 - N .. N - 1;  --  and that: \

      Placed : array (Column) of Row;
      Row_Used : array (Row) of Boolean := (others => False);
      Sum_Used : array (Sum) of Boolean := (others => False);
      Diff_Used : array (Difference) of Boolean := (others => False);

      procedure Place (C : Column) is
      begin
         for R in Row loop
            declare
               S : constant Sum := R + C;
               D : constant Difference := R - C;
            begin
               if not (Row_Used (R) or Sum_Used (S) or Diff_Used (D)) then
                  Placed (C) := R;
                  if C = Column'Last then
                     declare
                        Image : String (1 .. N);
                     begin
                        for K in Column loop
                           Image (K) := Character'Val
                             (Character'Pos ('0') + Placed (K));
                        end loop;
                        Report (Image);
                     end;
                  else
                     Row_Used (R) := True;
                     Sum_Used (S) := True;
                     Diff_Used (D) := True;
                     Place (C + 1);
                     Row_Used (R) := False;
                     Sum_Used (S) := False;
                     Diff_Used (D) := False;
                  end if;
               end if;
            end;
         end loop;
      end Place;
   begin
      Place (Column'First);
   end Solve;

   Count : Natural := 0;

   procedure Show (Row_Of : String) is
   begin
      Count := Count + 1;
      if Count = 1 then
         for R in Row_Of'Range loop
            for C in Row_Of'Range loop
               Put (if Character'Pos (Row_Of (C)) - Character'Pos ('0') = R
                    then " Q" else " .");
            end loop;
            New_Line;
         end loop;
      end if;
   end Show;

   procedure Solve_4 is new Solve (4, Show);
   procedure Solve_6 is new Solve (N => 6, Report => Show);
   procedure Solve_8 is new Solve (N => 8, Report => Show);
begin
   Solve_4;
   Put_Line ("4 queens:" & Count'Image & " solutions");
   Count := 0;
   Solve_6;
   Put_Line ("6 queens:" & Count'Image & " solutions");
   Count := 0;
   Solve_8;
   Put_Line ("8 queens:" & Count'Image & " solutions");
end N_Queens;
