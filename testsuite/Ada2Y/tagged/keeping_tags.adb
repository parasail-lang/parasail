--  An object keeps its tag when it is converted to an ancestor type, or
--  passed as a parameter of one, but a copy has the tag of its declared type

with Ada.Text_IO; use Ada.Text_IO; with Ada.Tags; use Ada.Tags;
procedure S9 is
   package P is
      type R is tagged null record;
      function H (X : R) return Integer is (1);
      type A is new R with null record;
      function H (X : A) return Integer is (2);
      type B is new A with record Q : Integer := 5; end record;
      function H (X : B) return Integer is (3);
      type C is new B with null record;
      function H (X : C) return Integer is (4);
      function T (X : R'Class) return Integer is (H (X));
   end P;
   use P;
   Z : C; Y : B := B (Z); X : A := A (Z); W : R := R (Z); V : A := A (Y); U : R := R (X);
   K : R'Class := Z; L : R'Class := B (Z); M : R'Class := X; type Acc is access all R'Class; N : Acc := new B'(B (Z));
begin
   Put_Line (T (Z)'Image & T (Y)'Image & T (X)'Image & T (W)'Image & T (V)'Image & T (U)'Image);
   Put_Line (T (K)'Image & T (L)'Image & T (M)'Image);
   Y := B (Z); W := R (Y); K := R'Class (Z); 
   Put_Line (T (Y)'Image & T (W)'Image & T (K)'Image);
end S9;
