--  Operators of real, modular and string types, and "**"
with Ada.Text_IO; use Ada.Text_IO;
procedure Numeric_Types is
   package P is
      type T is new Integer;
      type F is new Float;
      type Fix is delta 0.25 range -100.0 .. 100.0;
      type S is new String;
      type M is mod 8;
   end P;
   generic
      type T is private;
      with function "**" (L : T; R : Natural) return T is <>;
      with function "*" (L, R : T) return T is <>;
   function G (L : T; R : Natural) return T;
   function G (L : T; R : Natural) return T is (L ** R * L);
   function "**" (L : P.T; R : Natural) return P.T renames P."**";
   function "*" (L, R : P.T) return P.T renames P."*";
   function "**" (L : P.F; R : Integer) return P.F renames P."**";
   function "**" (L : P.M; R : Natural) return P.M renames P."**";
   function "+" (L, R : P.Fix) return P.Fix renames P."+";
   function "&" (L, R : P.S) return P.S renames P."&";
   function "&" (L : P.S; R : Character) return P.S renames P."&";
   function "abs" (R : P.F) return P.F renames P."abs";
   function "-" (R : P.F) return P.F renames P."-";
   function "-" (R : P.T) return P.T renames P."-";
   function H is new G (P.T);
   function I is new G (Integer);
   A : P.T := P."-" (3);
   B : P.T := P."+" (A, 1);
   C : P.T := P."-" (P."-" (2));
begin
   Put_Line (P.T'Image (H (2, 3)) & Integer'Image (I (2, 3)));
   Put_Line (Integer'Image (Integer (P.F'(2.0) ** 3)) & Integer'Image (Integer (P.F'(0.5) ** (-3))));
   Put_Line (P.M'Image (P.M'(3) ** 2));
   Put_Line (P.Fix'Image (P.Fix'(1.25) + 1.0));
   Put_Line (String ((P.S'("ab") & "cd") & 'e'));
   Put_Line (Integer'Image (Integer (abs P.F'(-2.0))) & Integer'Image (Integer (-P.F'(2.0))));
   Put_Line (P.T'Image (A) & P.T'Image (B) & P.T'Image (C) & P.T'Image (-A));
end Numeric_Types;
