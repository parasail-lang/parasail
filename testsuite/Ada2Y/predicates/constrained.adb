with Ada.Text_IO; use Ada.Text_IO;
procedure Constrained is
   --  A constraint of a type with a predicate that reads other components
   type A is array (Positive range <>) of Positive;
   type T (N : Positive) is record
      C : A (1 .. N);
   end record
     with Dynamic_Predicate => T.C'Length = T.N and then T.C (1) = 1;
   X : T (2) := (N => 2, C => (1, 2));
begin
   Put_Line (X.C (2)'Image);
   X := (N => 2, C => (1, 5));
   Put_Line (X.C (2)'Image);
end Constrained;
