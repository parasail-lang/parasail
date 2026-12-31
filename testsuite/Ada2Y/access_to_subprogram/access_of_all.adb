with Ada.Text_IO; use Ada.Text_IO;
procedure Access_Of_All is
   type M is access function (A : Integer) return Integer;
   type D is access function (A : Integer) return Integer;
   type Q is access procedure; type Q2 is access procedure;
   function Inc (A : Integer) return Integer is (A + 1);
   procedure Hello is begin Put_Line ("Hello"); end Hello;
   V, Nul : M := null; W : D; X : Q := Hello'Access; Y : Q2 := X.all'Access;
   function Get return M is (V);
   procedure Anon (G : not null access function (A : Integer) return Integer) is
   begin Put_Line (Integer'Image (G (10))); end Anon;
   procedure Outer (G : in out M; H : M) is
      K : D := H.all'Access;
   begin K := G.all'Access; Anon (G.all'Access); Anon (H.all'Access); Put_Line (Integer'Image (K (3))); end Outer;
   type R is record F : M; end record; Z : R;
begin
   V := Inc'Access; W := V.all'Access; Y.all; Put_Line (Integer'Image (W (0)));
   W := Get.all'Access; Put_Line (Integer'Image (W (1))); Z.F := V; W := Z.F.all'Access; Put_Line (Integer'Image (W (2)));
   Outer (V, V);
   begin W := Nul.all'Access; Put_Line ("wrong"); exception when Constraint_Error => Put_Line ("CE"); end;
end Access_Of_All;
