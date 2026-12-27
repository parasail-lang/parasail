with Ada.Text_IO; use Ada.Text_IO;
procedure Null_Aggregates is
   subtype Small is Integer range 0 .. 20;
   type A is array (Positive range <>) of Small'Base;
   X : constant A := (2 .. 1 => 0);
   Y : constant A (4 .. 3) := (others => 0);
   P : Positive := 5; Q : Natural := 7;
   Z : constant A := (1 => 1);
begin
   Put_Line (X'First'Image & X'Last'Image & Y'First'Image & Y'Last'Image);
   P := X'First; Q := X'Last; Put_Line (P'Image & Q'Image); P := Z'Last; Put_Line (P'Image);
end Null_Aggregates;
