--  The copy is made before the enclosing call
with Ada.Text_IO; use Ada.Text_IO;
procedure Copy_Time is
   subtype Small is Integer range 1 .. 5;
   V : Small := 2;

   function Set (X : in out Integer; To : Integer) return Integer is
   begin
      X := To;
      return To;
   end Set;

   procedure Show (Value : Integer) is
   begin
      Put_Line ("result" & Value'Image & ", V =" & V'Image);
   end Show;
begin
   Show (Set (V, 4));  --  prints V = 2, must be 4
   Put_Line ("V =" & V'Image);
   Show (Set (V, 9));  --  Show is called, must not be
exception
   when Constraint_Error => Put_Line ("Constraint_Error");
end Copy_Time;
