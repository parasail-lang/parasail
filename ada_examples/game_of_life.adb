--  Conway's Game of Life on a torus: a glider moves across the board.
--  The indices have a modular type, so that they wrap around.

with Ada.Text_IO; use Ada.Text_IO;
procedure Game_Of_Life is

   type Row_Index is mod 8;
   type Column_Index is mod 12;
   type Board is array (Row_Index, Column_Index) of Boolean;

   function Neighbors (B : Board; R : Row_Index; C : Column_Index)
     return Natural is
      Count : Natural := 0;
   begin
      for I in Row_Index range 0 .. 2 loop
         for J in Column_Index range 0 .. 2 loop
            if (I /= 1 or else J /= 1) and then B (R + I - 1, C + J - 1) then
               Count := Count + 1;
            end if;
         end loop;
      end loop;
      return Count;
   end Neighbors;

   function Next (B : Board) return Board is
   begin
      return Result : Board do
         for R in Row_Index loop
            for C in Column_Index loop
               Result (R, C) :=
                 (case Neighbors (B, R, C) is
                     when 2 => B (R, C),
                     when 3 => True,
                     when others => False);
            end loop;
         end loop;
      end return;
   end Next;

   procedure Show (B : Board; Generation : Natural) is
      Line : String (1 .. Column_Index'Modulus);
   begin
      Put_Line ("Generation" & Generation'Image);
      for R in Row_Index loop
         for C in Column_Index loop
            Line (Column_Index'Pos (C) + 1) := (if B (R, C) then '#' else '.');
         end loop;
         Put_Line (Line);
      end loop;
   end Show;

   World : Board :=
     (0 => (1 => True, others => False),
      1 => (2 => True, others => False),
      2 => (0 | 1 | 2 => True, others => False),
      others => (others => False));
begin
   Show (World, 0);
   for Generation in 1 .. 24 loop
      World := Next (World);
      if Generation mod 12 = 0 then
         Show (World, Generation);
      end if;
   end loop;
end Game_Of_Life;
