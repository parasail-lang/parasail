--  Quantified expressions over arrays with several dimensions and over the
--  results of functions
with Ada.Text_IO; use Ada.Text_IO;
procedure Arrays is
   type Vector is array (Positive range <>) of Integer;
   type Matrix is array (Positive range <>, Boolean range <>) of Integer;
   M : constant Matrix := [[1, 2], [3, 4], [5, 6]];
   Calls : Natural := 0;

   procedure Put (What : String; B : Boolean) is
   begin
      Put_Line (What & ": " & B'Image);
   end Put;

   function Values (Last : Integer) return Vector is
   begin
      Calls := Calls + 1;
      return [for I in 1 .. Last => 10 * I];
   end Values;

   function Squares return Matrix is
     ([for I in 1 .. 2 => [for B in Boolean => I * I]]);
begin
   Put ("all of a matrix", (for all E of M => E > 0));
   Put ("some of a matrix", (for some E of M => E = 7));
   Put ("in reverse", (for some E of reverse M => E = 1));
   Put ("filter", (for all E of M when E > 3 => E in 4 .. 6));
   Put ("empty matrix", (for some E of Matrix'(1 .. 0 => [1, 2]) => E = E));
   Put ("function", (for all E of Values (3) => E mod 10 = 0));
   Put ("function, some", (for some E of Values (3) => E = 30));
   Put_Line ("calls:" & Calls'Image);
   Put ("matrix from a function", (for some E of Squares => E = 4));
   Put ("nested",
        (for all E of M => (for some F of Values (E) => F = 10 * E)));
   Put ("in a condition",
        (if (for all E of M => E < 7) then Calls = 8 else False));
end Arrays;
