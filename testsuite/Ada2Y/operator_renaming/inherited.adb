--  Renaming of inherited operators and other subprograms
with Ada.Text_IO; use Ada.Text_IO;
procedure Inherited is
   package X is
      type T is new Integer;
      function "+" (L, R : T) return T;
      function F (L : T) return T;
      function "<" (L, R : T) return Boolean;
      procedure Show (L : T; S : String := "x");
   end X;
   package body X is
      function "+" (L, R : T) return T is
      begin
         return T (Integer (L) + Integer (R) + 100);
      end "+";
      function F (L : T) return T is
      begin
         return L * 2;
      end F;
      function "<" (L, R : T) return Boolean is
      begin
         return Integer (L) > Integer (R);
      end "<";
      procedure Show (L : T; S : String := "x") is
      begin
         Put_Line (S & T'Image (L));
      end Show;
   end X;
   package P is
      type D is new X.T;
      type E is new D;
      function "+" (L, R : E) return E;
      type U is new Integer;
   end P;
   package body P is
      function "+" (L, R : E) return E is
      begin
         return 7;
      end "+";
   end P;
   procedure Test is
      function "+" (L, R : P.D) return P.D renames P."+";
      function "+" (L, R : P.E) return P.E renames P."+";
      function "+" (L, R : P.U) return P.U renames P."+";
      function "<" (L, R : P.D) return Boolean renames P."<";
      function "<" (L, R : P.U) return Boolean renames P."<";
      function ">" (L, R : P.D) return Boolean renames P.">";
      function F (L : P.D) return P.D renames P.F;
      procedure Show (L : P.D; S : String := "y") renames P.Show;
      A : P.D := 1; B : P.E := 2; C : P.U := 3;
   begin
      Put_Line (P.D'Image (A + A)); Put_Line (P.E'Image (B + B)); Put_Line (P.U'Image (C + C));
      Put_Line (Boolean'Image (A < 2) & Boolean'Image (A > 2) & Boolean'Image (C < 5));
      Put_Line (P.D'Image (F (A)));
      Show (A); Show (A, "z");
      Put_Line (P.D'Image (P."+" (A, A)));
      Put_Line (P.U'Image (P."+" (C, C)));
   end Test;
begin
   Test;
end Inherited;
