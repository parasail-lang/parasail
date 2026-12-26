--  Declarations among statements

with Ada.Text_IO; use Ada.Text_IO;
procedure Late_Declarations is
   X : Integer := 1;
begin
   X := X + 1;
   Y : Integer := 2;
   Put_Line (X'Image);
   if X > 1 then
      Z : constant String := "a";
      Put_Line (Z);
   end if;
   T : array (1 .. 3) of Integer;
   for I in 1 .. 3 loop
      A, B : Integer;
      null;
   end loop;
end Late_Declarations;
