with Ada.Text_IO; use Ada.Text_IO;
procedure local_types is
   package P is
      type R is record A : Integer := 4;
      S : String (1 .. 3) := "abc";
      end record;
      procedure Up (X : in out R; By : Integer := 1);
      function Get (X : R) return Integer;
      function Mk (A : Integer) return R;
      function "+" (L, R : P.R) return P.R;
      type D is range 1 .. 10; procedure Bump (X : in out D);
      type C is (Red, Green, Blue); function Next (X : C) return C;
   end P;
   package body P is
      procedure Up (X : in out R; By : Integer := 1) is
      begin X.A := X.A + By;
      end Up;
      function Get (X : R) return Integer is (X.A);
      function Mk (A : Integer) return R is (A, "xyz");
      function "+" (L, R : P.R) return P.R is ((L.A + R.A, L.S));
      procedure Bump (X : in out D) is begin X := X + 1; end Bump;
      function Next (X : C) return C
        is (if X = C'Last then C'First else C'Succ (X));
   end P;
   package Q is
      type F is new P.R; type E is new P.D range 1 .. 5; type G is new P.C;
      function Get (X : F) return Integer;   -- overrides
      type H is new F;
   end Q;
   package body Q is
      function Get (X : F) return Integer is (100 + P.Get (P.R (X)));
   end Q;
   use Q;
   Z : F; Y : E := 3; W : G := Red; V : H; Arr : array (1 .. 2) of F;
begin
   Up (Z); Up (Z, By => 5); Put_Line (Integer'Image (Get (Z)) & Z.S);
   Up (V); Put_Line (Integer'Image (Get (V)));
   Z := Mk (7) + Z; Put_Line (Integer'Image (Q.Get (Z)) & Z.S);
   Q.Up (Z); Put_Line (Integer'Image (Z.A));
   Bump (Y); Put_Line (E'Image (Y)); Q.Bump (Y);  Put_Line (E'Image (Y));
   W := Next (Next (W));
   Put_Line (G'Image (W));
   W := Q.Next (W);
   Put_Line (G'Image (W));
   Put_Line (Integer'Image (Arr (2).A));
   Up (Arr (2));
   Put_Line (Integer'Image (Get (Arr (2))));
end local_types;
