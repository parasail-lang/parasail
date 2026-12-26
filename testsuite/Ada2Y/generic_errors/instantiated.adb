--  The body is only legal for some types.  The mistakes are reported once, in
--  the generic unit, although the instances would be legal.
with Ada.Text_IO;
procedure Instantiated is
   generic
      type T is private;
   procedure Show (X : T);
   procedure Show (X : T) is
   begin
      Ada.Text_IO.Put_Line (Integer'Image (X));       --  T is not Integer
      Ada.Text_IO.Put_Line (Integer'Image (X + 1));   --  no "+" for T
   end Show;

   procedure Show_1 is new Show (Integer);
   procedure Show_2 is new Show (Natural);
begin
   Show_1 (1);
   Show_2 (2);
end Instantiated;
