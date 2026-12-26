--  Array aggregates in brackets, and reduction expressions

with Ada.Text_IO; use Ada.Text_IO;
procedure M5 is
   type V is array (Positive range <>) of Integer;
   type Idx is range 5 .. 9; type W is array (Idx range <>) of Character;
   procedure Show (X : V) is begin Put (X'First'Image & X'Last'Image & ":"); for Y of X loop Put (Y'Image); end loop; New_Line; end Show;
   A : V := [1, 2, 3]; B : V := [2 => 5, 3 => 6];
   C : W := [for I in 6 .. 8 => Character'Val (60 + I)];
   I : constant Integer := 100;
   S : Integer := [for K in 1 .. 4 => K * K]'Reduce ("+", 0);
begin
   Show (A); Show (B); Show ([7, 8]); Show ([for J in 4 .. 6 => J + I]);
   Put_Line (C'First'Image & C'Last'Image & C (6) & C (8) & S'Image);
end M5;
