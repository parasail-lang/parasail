--  Renaming of each kind of predefined operator of a type of a package
with Ada.Text_IO; use Ada.Text_IO;
procedure Predefined is
   package P is
      type T is new Integer;
      type F is new Float;
      type E is (Red, Green, Blue);
      type D is new E;
      type M is mod 16;
      type R is record X : Integer; end record;
      type DR is new R;
      type A is array (1 .. 3) of Boolean;
      type DA is new A;
      type S is new String (1 .. 3);
      type I is range 1 .. 100;
      type Ptr is access Integer;
      type DP is new Ptr;
   end P;
   function Add (L, R : P.T) return P.T renames P."+";
   function Neg (R : P.T) return P.T renames P."-";
   function Minus (L, R : P.T) return P.T renames P."-";
   function Power (L : P.T; R : Natural) return P.T renames P."**";
   function Greater (L, R : P.T) return Boolean renames P.">";
   function Fdiv (L, R : P.F) return P.F renames P."/";
   function Eq_D (L, R : P.D) return Boolean renames P."=";
   function Ne_D (L, R : P.D) return Boolean renames P."/=";
   function Lt_D (L, R : P.D) return Boolean renames P."<";
   function Band (L, R : P.M) return P.M renames P."and";
   function Eq_R (L, R : P.DR) return Boolean renames P."=";
   function Ne_R (L, R : P.DR) return Boolean renames P."/=";
   function Xor_A (L, R : P.DA) return P.DA renames P."xor";
   function Not_A (R : P.DA) return P.DA renames P."not";
   function Eq_S (L, R : P.S) return Boolean renames P."=";
   function Le_I (L, R : P.I) return Boolean renames P."<=";
   function Eq_P (L, R : P.DP) return Boolean renames P."=";
   function Abs_T (R : P.T) return P.T renames P."abs";
   function Modu (L, R : P.T) return P.T renames P."mod";
   function Remd (L, R : P.T) return P.T renames P."rem";
   use type P.T, P.F, P.M;
begin
   Put_Line (P.T'Image (Add (3, 4)) & P.T'Image (Neg (3)) & P.T'Image (Minus (3, 5))
      & P.T'Image (Power (2, 5)) & P.T'Image (Abs_T (-4))
      & P.T'Image (Modu (-4, 3)) & P.T'Image (Remd (-4, 3)));
   Put_Line (Boolean'Image (Greater (3, 4)));
   Put_Line (Integer'Image (Integer (Fdiv (9.0, 3.0))));
   Put_Line (Boolean'Image (Eq_D (P.Red, P.Red)) & Boolean'Image (Ne_D (P.Red, P.Red)) & Boolean'Image (Lt_D (P.Red, P.Blue)));
   Put_Line (P.M'Image (Band (6, 3)));
   Put_Line (Boolean'Image (Eq_R ((X => 1), (X => 1))) & Boolean'Image (Ne_R ((X => 1), (X => 1))));
   Put_Line (Boolean'Image (Xor_A ((True, False, True), (True, True, True)) (2))
      & Boolean'Image (Not_A ((True, False, True)) (2)));
   Put_Line (Boolean'Image (Eq_S ("abc", "abc")) & Boolean'Image (Le_I (3, 2)) & Boolean'Image (Eq_P (null, null)));
end Predefined;
