--  Some of the operators are overridden, or inherited
with Ada.Text_IO; use Ada.Text_IO;
procedure Overridden is
   package P is
      type T is new Integer;
      function "+" (L, R : T) return T;    --  overrides
      type R is record X : Integer; end record;
      function "=" (L, R : Overridden.P.R) return Boolean;
      type D is new T;       --  inherits "+"
      type DR is new R;
   end P;
   package body P is
      function "+" (L, R : T) return T is (T (Integer (L) + Integer (R) + 100));
      function "=" (L, R : Overridden.P.R) return Boolean is (L.X mod 10 = R.X mod 10);
   end P;
   function "+" (L, R : P.T) return P.T renames P."+";
   function "+" (L, R : P.D) return P.D renames P."+";
   function "=" (L, R : P.DR) return Boolean renames P."=";
   function "-" (L, R : P.D) return P.D renames P."-";
   A : P.T := 1; B : P.D := 2;
   X : P.DR := (X => 11); Y : P.DR := (X => 21);
begin
   Put_Line (P.T'Image (A + A) & P.D'Image (B + B) & P.D'Image (B - B));
   Put_Line (Boolean'Image (X = Y) & Boolean'Image (X /= Y));
end Overridden;
