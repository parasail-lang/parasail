--  P."+" can be inherited from a type of another package
with Ada.Text_IO; use Ada.Text_IO;
procedure Inherited_Calls is
   package X is
      type T is new Integer;
      function "+" (L, R : T) return T;
      function "-" (R : T) return T;
      function "<" (L, R : T) return Boolean;
   end X;
   package body X is
      function "+" (L, R : T) return T is
      begin
         return T (Integer (L) + Integer (R) + 100);
      end "+";
      function "-" (R : T) return T is
      begin
         return T (Integer (R) + 100);
      end "-";
      function "<" (L, R : T) return Boolean is
      begin
         return Integer (L) > Integer (R);
      end "<";
   end X;
   package P is
      type D is new X.T;
      type U is new Integer;
      function "+" (L, R : U) return U;
   end P;
   package body P is
      function "+" (L, R : U) return U is
      begin
         return U (Integer (L) + Integer (R) + 1000);
      end "+";
   end P;
   function "+" (L, R : P.D) return P.D;
   function "+" (L, R : P.D) return P.D is
   begin
      return P."+" (P."+" (L, R), 10000);
   end "+";
   function "-" (R : P.D) return P.D is
   begin
      return P."-" (R);
   end "-";
   function "<" (L, R : P.D) return Boolean is
   begin
      return not P."<" (L, R);
   end "<";
   A : P.D := 1; C : P.U := 3;
begin
   Put_Line (P.D'Image (A + A) & P.D'Image (P."+" (A, A)) & P.U'Image (P."+" (C, C)));
   Put_Line (P.D'Image (-A) & P.D'Image (P."-" (A)));
   Put_Line (Boolean'Image (A < 2) & Boolean'Image (P."<" (A, 2)) & Boolean'Image (P.">" (A, 2)));
end Inherited_Calls;
