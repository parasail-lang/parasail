--  Operators as actual parameters of instances
with Ada.Text_IO; use Ada.Text_IO;
procedure Actuals is
   type Vec is array (Positive range <>) of Integer;
   type Flags is array (1 .. 3) of Boolean;
   package P is
      type T is new Integer;
      type V is new Vec;
      type M is mod 16;
   end P;
   generic
      type T (<>) is private;
      with function "&" (L, R : T) return T is <>;
   function Twice (X : T) return T;
   function Twice (X : T) return T is (X & X);
   generic
      type T is private;
      with function "**" (L : T; R : Natural) return T is <>;
      with function "and" (L, R : T) return T is <>;
      with function "not" (R : T) return T is <>;
   function Gen (L : T; R : Natural) return T;
   function Gen (L : T; R : Natural) return T is (L ** R and not L);
   generic
      type T is private;
      with function Join (L, R : T) return T;
      with function Neg (R : T) return T;
   function Gen2 (L, R : T) return T;
   function Gen2 (L, R : T) return T is (Join (L, Neg (R)));
   function Two is new Twice (String);
   function Two is new Twice (Vec);
   function Mo is new Gen (P.M, P."**", P."and", P."not");
   function Fl is new Gen2 (Flags, "or", "not");
   function Pt is new Gen2 (P.T, P."-", P."-");
   N : Natural := 3;
   use type P.T;
   function "**" (L : P.T; R : Natural) return P.T is (L - P.T (R));
   A : P.T := 2;
   I : Integer := 2;
begin
   Put_Line (Integer'Image (Two (Vec'(1, 2))'Length));
   Put_Line (P.M'Image (Mo (3, 2)));
   Put_Line (Boolean'Image (Fl ((True, False, True), (True, False, True)) (2)));
   Put_Line (P.T'Image (Pt (3, 4)));
   Put_Line (P.T'Image (A ** N) & Integer'Image (I ** N) & P.T'Image (P."**" (A, N)) & P.T'Image (P."**" (A, 4)));
end Actuals;
