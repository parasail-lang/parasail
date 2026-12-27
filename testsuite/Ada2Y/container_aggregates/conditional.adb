--  Aggregates in the branches of conditional expressions.  GNAT 15 cannot
--  compile this; the results were checked by hand.
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
procedure Conditional is
   package Vs is new Ada.Containers.Vectors (Positive, Integer);
   use Vs;

   function Total (V : Vector) return Integer is
      T : Integer := 0;
   begin
      for X of V loop T := T + X; end loop;
      return T;
   end Total;
   procedure Try (N : Integer) is
      A : constant Vector :=
        (case N is
            when 0      => [],
            when 1      => [1, 2],
            when others => [for I in 1 .. N => I]);
      B : Vector :=
        (if N = 0 then Vector'([7]) else (case N is when 1 => [8, 9], when others => A));
   begin
      Put_Line (N'Image & Total (A)'Image & Total (B)'Image
        & Total ((case N is when 0 => [5], when others => [N, N]))'Image);
      B := (case N is when 0 => [3], when others => [4, 5]);
      Put_Line (Total (B)'Image);
   end Try;
begin
   for N in 0 .. 3 loop Try (N); end loop;
end Conditional;
