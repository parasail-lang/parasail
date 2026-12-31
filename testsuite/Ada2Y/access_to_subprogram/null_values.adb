with Ada.Text_IO; use Ada.Text_IO;
procedure Null_Values is
   type M is access function (A : Integer) return Integer;
   type Pr is access procedure (A : Integer);
   type R is record F : M; end record;
   type A is array (1 .. 2) of Pr;
   function Inc (A : Integer) return Integer is (A + 1);
   function Dec (A : Integer) return Integer is (A - 1);
   X : R; Y : A;
   procedure Show (A : Integer) is begin Put_Line ("Show" & A'Image); end Show;
   procedure In_Par (G : M) is begin Put_Line (Integer'Image (G (0))); end In_Par;
   procedure Anon (G : access function (A : Integer) return Integer) is
   begin Put_Line (Integer'Image (G (0))); exception when Constraint_Error => Put_Line ("CE anon"); end Anon;
   procedure Out_Par (G : out M; H : in out M) is
      procedure Nested is begin Put_Line (Integer'Image (H (0)) & Integer'Image (G.all (0))); end Nested;
   begin
      G := H; H := Dec'Access; Nested; H := null; Nested;
   exception when Constraint_Error => Put_Line ("CE out");
   end Out_Par;
   V, W : M;
begin
   begin In_Par (V); exception when Constraint_Error => Put_Line ("CE 1"); end;
   begin Put_Line (Integer'Image (X.F (1))); exception when Constraint_Error => Put_Line ("CE 2"); end;
   begin Y (1) (1); exception when Constraint_Error => Put_Line ("CE 3"); end;
   begin Put_Line (Integer'Image (V.all (1))); exception when Constraint_Error => Put_Line ("CE 4"); end;
   Anon (null); Anon (Inc'Access);
   W := Inc'Access; Out_Par (V, W); Put_Line (Integer'Image (V (0))); Put_Line (Boolean'Image (W = null));
   Y (2) := Show'Access; Y (2) (7); X.F := V; Out_Par (V, X.F); In_Par (V);
end Null_Values;
