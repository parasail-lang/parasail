--  A formal package whose generic package has formal types with defaults,
--  RM 12.7
with Ada.Text_IO; use Ada.Text_IO;
procedure Formal_Packages is
   type Unit is (Gram, Cup);
   subtype Small is Integer range 1 .. 12;

   generic
      type Quantity is range <> or use Small;
      type Measure is (<>) or use Unit;
      Start : Quantity := 3;
      with function Next (Q : Quantity) return Quantity is Quantity'Succ;
   package Recipes is
      Q : Quantity := Next (Start);
      M : Measure := Measure'Last;
   end Recipes;

   --  The types are the defaults, and the generic unit can use that
   generic
      with package R is new Recipes;
   package Uses_Defaults is
      N : Integer := R.Q;
      U : Unit := R.M;
   end Uses_Defaults;

   generic
      with package R is new Recipes (Measure => Boolean);
   package Uses_One_Default is
      N : Integer := R.Q;
      B : Boolean := R.M;
   end Uses_One_Default;

   --  Any types will do
   generic
      with package R is new Recipes (<>);
   package Uses_Any is
      N : Integer := Integer (R.Q);
      L : R.Measure := R.M;
      type List is array (R.Measure) of R.Quantity;
   end Uses_Any;

   generic
      with package R is new Recipes (others => <>);
   package Uses_Others is
      N : R.Quantity := R.Quantity'Last;
   end Uses_Others;

   generic
      with package R is new Recipes (Quantity => Integer, others => <>);
   package Uses_Some is
      N : Integer := R.Q;
      L : R.Measure := R.M;
   end Uses_Some;

   package A is new Recipes;
   package B is new Recipes (Measure => Boolean);
   subtype Letter is Character range 'a' .. 'c';
   package C is new Recipes (Integer, Letter);
   package P is new Uses_Defaults (A);
   package Q is new Uses_One_Default (B);
   package S is new Uses_Any (B);
   package T is new Uses_Others (C);
   package U is new Uses_Some (C);
begin
   Put_Line (P.N'Image & " " & P.U'Image);
   Put_Line (Q.N'Image & " " & Q.B'Image);
   Put_Line (S.N'Image & " " & S.L'Image & S.List'Length'Image);
   Put_Line (Boolean'Image (T.N = Integer'Last));
   Put_Line (U.N'Image & " " & Character'Image (U.L));
end Formal_Packages;
