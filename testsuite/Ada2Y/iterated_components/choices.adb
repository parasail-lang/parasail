with Ada.Text_IO; use Ada.Text_IO;
--  Iterated components with several choices, or "others"
procedure Choices is
   type Vec is array (Integer range <>) of Integer;
   subtype Six is Vec (1 .. 6);
   type Mat is array (1 .. 2, 1 .. 3) of Integer;
   type R is record A : Six; N : Integer; end record;
   type VV is array (1 .. 2) of Six;
   procedure P (V : Vec) is
   begin
      Put (V'First'Image & V'Last'Image & ":");
      for X of V loop Put (X'Image); end loop;
      New_Line;
   end P;
   procedure Q (V : Six) is begin P (V); end Q;
   procedure M (X : Mat) is
   begin
      for I in X'Range (1) loop for J in X'Range (2) loop Put (X (I, J)'Image); end loop; end loop;
      New_Line;
   end M;
   function F return Six is ([3 => 1, others => 7]);
   function G return Six is begin return [for I in others => I * 2]; end G;
   V : Six := [2 => 1, others => 8];
   W : Vec (3 .. 5) := [4 => 1, others => 8];
   Z : R := ([2 => 5, others => 6], 3);
   ZZ : VV := [[others => 1], [for I in 2 .. 3 => I, others => 0]];
   T : Mat := [1 => [2 => 7, others => 1], others => [others => 4]];
   U : VV;
   K : constant Integer := 2;
begin
   P (V); P (W); P (Z.A); P (ZZ (1)); P (ZZ (2)); M (T);
   Q ([1 => 1, others => 8]); Q ((1 => 1, others => 8)); P (F); P (G);
   V := [2 .. K + 1 => 1, others => 8]; P (V);
   V := [for I in 1 | 3 => I, for K in others => K * 10]; P (V);
   W := [for I in 4 .. 5 => I, others => 8]; P (W);
   W := (for K in 5 => K, for K in others => -K); P (W);
   Z := ([2 => 5, for I in others => I], 3);   P (Z.A);
   Z.A := [others => 3]; P (Z.A);
   U := [others => [2 => 5, others => 6]]; P (U (2));
   U := (others => (for I in 2 .. K + 1 => 5, others => 6)); P (U (2));
   U (1) := (if K > 1 then [K => 5, others => 6] else [others => 0]); P (U (1));
   T := [for I in 1 .. 2 => [for J in others => I * 10 + J]]; M (T);
   T := (others => (others => 9)); M (T);
   T := [for I in others => (for J in others => I * 10 - J)]; M (T);
   P (Six'[1 => 0, others => 2]);
end Choices;
