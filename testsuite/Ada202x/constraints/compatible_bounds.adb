--  Results of "out" parameters, and the bounds of subtypes

with Ada.Text_IO; use Ada.Text_IO;
procedure Compatible_Bounds is
   subtype Small is Integer range 1 .. 5;
   type U is array (Small range <>) of Integer;
   type A is array (Integer range <>) of Integer;
   N : Integer := 8;
   procedure Set (X : out Integer) is begin X := N; end Set;
   procedure Inc (X : in out Integer) is begin X := X + N; end Inc;
   S : Small := 1;
   generic type T is range <>; package G is F : T := T'First; end G;
   type R is range 3 .. 9; package GR is new G (R);
   type D (L : Integer) is record X : A (1 .. L); end record;
   D3 : D (3) := (3, (1, 2, 3));
   D4 : D (4) := (4, (1, 2, 3, 4));
begin
   begin Set (S); Put_Line ("no 1"); exception when Constraint_Error => Put_Line ("ok 1"); end;
   begin Inc (S); Put_Line ("no 2"); exception when Constraint_Error => Put_Line ("ok 2"); end;
   Put_Line (GR.F'Image);
   declare X : U (3 .. N); begin Put_Line ("no 3"); end;
exception when Constraint_Error => Put_Line ("ok 3");
   begin D3 := D4; Put_Line ("no 6"); exception when Constraint_Error => Put_Line ("ok 6"); end;
   begin D4.X (N) := 1; Put_Line ("no 7"); exception when Constraint_Error => Put_Line ("ok 7"); end;
end Compatible_Bounds;
