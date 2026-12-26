--  Array aggregates with iterated component associations

with Ada.Text_IO; use Ada.Text_IO;
procedure M4 is
   type V is array (Positive range <>) of Integer;
   type M is array (Positive range <>, Positive range <>) of Integer;
   type E is (A, B, C); type EA is array (E) of Integer;
   procedure Show (X : V) is begin Put (X'First'Image & X'Last'Image & ":"); for Y of X loop Put (Y'Image); end loop; New_Line; end Show;
   Q : V (1 .. 4) := (for I in 1 .. 4 => I * 10);
   Z : EA := (for X in E => E'Pos (X));
   R : V (1 .. 6) := (1 => 5, for I in 2 .. 4 => I, others => 0);
   T : M (1 .. 2, 1 .. 3) := (for I in 1 .. 2 => (for J in 1 .. 3 => I * J));
begin
   Show (Q); Show ((for I in 2 .. 5 => I)); Show (R);
   for X of Z loop Put (X'Image); end loop; New_Line;
   for X of Z loop Put (X'Image); end loop; New_Line; Put_Line (T (2, 3)'Image);
end M4;
