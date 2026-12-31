with Ada.Text_IO; use Ada.Text_IO;
procedure Derived_Types is
   package P is
      type M is access function (A : Integer) return Integer;
      type D is new M;
      type E is new D;
      type Q is access procedure;
      type R is new Q;
      type T is private;
      function Make return T;
      function Call (X : T; N : Integer) return Integer;
   private
      type T is new M;
   end P;
   function Inc (A : Integer) return Integer is (A + 1);
   package body P is
      function Make return T is (Inc'Access);
      function Call (X : T; N : Integer) return Integer is (X (N));
   end P;
   use P;
   procedure Hello is begin Put_Line ("Hello"); end Hello;
   type Rec is record F : D; end record;
   subtype Sd is not null D;
   V : D := Inc'Access; W : M := M (V); X : E := E (V); Y : R := Hello'Access;
   Z : Rec; N : D;
   Arr : array (1 .. 2) of E := (others => X);
   function Get return D is (V);
   procedure Par (G : D; H : in out D) is
   begin Put_Line (Integer'Image (G (1)) & Integer'Image (H.all (2))); H := null; end Par;
   U : Sd := V;
begin
   Put_Line (Integer'Image (V (0)) & Integer'Image (W (1)) & Integer'Image (X (2)));
   Y.all; Z.F := V; Put_Line (Integer'Image (Z.F (5)) & Integer'Image (Arr (2) (6)) & Integer'Image (Get.all (7)));
   N := V; Par (V, N); Put_Line (Boolean'Image (N = null) & Boolean'Image (V /= null));
   Put_Line (Integer'Image (Call (Make, 8)) & Integer'Image (U (9)));
   begin Put_Line (Integer'Image (N (0))); exception when Constraint_Error => Put_Line ("CE"); end;
end Derived_Types;
