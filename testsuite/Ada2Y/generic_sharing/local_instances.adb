with Ada.Text_IO; use Ada.Text_IO;
with Shown; with Fold;
procedure Local_Instances is
   type R is record A : Integer := 7; B : Float := 1.0; end record;
   function Img (X : R) return String is (Integer'Image (X.A));
   type P is access Integer;
   function Img (X : P) return String is (if X = null then "null" else Integer'Image (X.all));
   package RL is new Shown (R, Img, (A => 5, B => 0.0));
   package IL is new Shown (Integer, Integer'Image, 3);
   package PL is new Shown (P, Img, null);
   function "+" (A, B : Character) return Character is (Character'Max (A, B));
   function Top is new Fold (Character, "+");
   function Sum is new Fold (Natural, "+");
   function Sub is new Fold (Natural, "-");
begin
   RL.Show ((1, 2.0)); RL.Show_Default; Put_Line (Boolean'Image (RL.Same ((1, 2.0), (1, 2.0))) & Boolean'Image (RL.Same ((1, 2.0), (1, 3.0))));
   IL.Show (4); IL.Show_Default; Put_Line (Boolean'Image (IL.Same (4, 4)));
   PL.Show (new Integer'(8)); PL.Show_Default; Put_Line (Boolean'Image (PL.Same (null, null)));
   Put_Line (Top ('a', 'z', 'q') & Integer'Image (Sum (1, 2, 3)));
   Put_Line (Integer'Image (Sub (1, 2, 3)));
exception
   when Constraint_Error => Put_Line ("range check");
end Local_Instances;
