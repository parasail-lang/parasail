--  Sings the song, a few verses of it.  Compare with
--  examples/bottles_on_wall.psl.

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Characters.Handling; use Ada.Characters.Handling;
procedure Bottles_On_Wall is

   subtype Bottle_Count is Natural range 0 .. 99;

   function Image (N : Bottle_Count) return String is
     (case N is
         when 0 => "no more bottles",
         when 1 => "1 bottle",
         when others => Natural'Image (N) (2 .. Natural'Image (N)'Last)
           & " bottles");

   function Capitalized (S : String) return String is
     (To_Upper (S (S'First)) & S (S'First + 1 .. S'Last));

   On_Wall : constant String := " of beer on the wall";
begin
   for N in reverse Bottle_Count range 0 .. 3 loop
      Put_Line (Capitalized (Image (N)) & On_Wall & ", "
                & Image (N) & " of beer.");
      if N > 0 then
         Put_Line ("Take one down and pass it around, "
                   & Image (N - 1) & On_Wall & ".");
      else
         Put_Line ("Go to the store and buy some more, "
                   & Image (Bottle_Count'Last) & On_Wall & ".");
      end if;
      New_Line;
   end loop;
end Bottles_On_Wall;
