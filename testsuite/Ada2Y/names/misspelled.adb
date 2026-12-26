--  Misspelled names of variables, types, operations, components, attributes,
--  exceptions and statements
with Ada.Text_IO; use Ada.Text_IO;
procedure Misspelled is
   Counter : Integer := 0;
   type Point is record
      Horizontal, Vertical : Integer := 0;
   end record;
   P : Point;
   Q : Pont;
   R : Integr := 0;
   procedure Increment (N : in out Integer) is
   begin
      N := N + 1;
   end Increment;
   E : Boolean := Ture;
begin
   Conter := 1;
   Counter := Cuonter + 1;
   Incremnt (Counter);
   P.Horizontl := 3;
   Put_Lin ("a");
   Ada.Text_IO.Put_Lien ("b");
   Put_Line (Integer'Imgae (Counter));
   Zork := 4;
   nul;
   exi;
   raise Constraint_Eror;
end Misspelled;
