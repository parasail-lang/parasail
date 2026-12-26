with Ada.Text_IO; use Ada.Text_IO;
procedure Hides_Use is
   package P is
      type Integer is new Standard.Integer range 1 .. 5;
      type Boolean is (No, Yes);
      Constraint_Error : exception;
      function "+" (L, R : Standard.Integer) return Standard.Integer;
   end P;
   package body P is
      function "+" (L, R : Standard.Integer) return Standard.Integer is (L * R);
   end P;
   use P;
   X : Integer := 9;
   B : Boolean := True;
begin
   Put_Line (Standard.Integer'Image (X) & Boolean'Image (B));
   raise Constraint_Error;
exception
   when Standard.Constraint_Error => Put_Line ("standard");
   when P.Constraint_Error => Put_Line ("P");
end Hides_Use;
