with Ada.Text_IO; use Ada.Text_IO;
procedure Missing_Begin is
   X : Integer := 1;

   procedure Show is
      Put_Line (Integer'Image (X));
   end Show;

   function Twice return Integer is
      Y : Integer;

      Y := X * 2;
      return Y;
   end Twice;

   procedure Check is
      if X = 1 then
         Show;
      end if;
   end Check;
begin
   X := Twice;
   Check;
end Missing_Begin;
