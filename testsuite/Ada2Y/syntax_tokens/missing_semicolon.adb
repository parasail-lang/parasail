with Ada.Text_IO; use Ada.Text_IO;
procedure Missing_Semicolon is
   X : Integer := 1
   Y : Integer := 2;
begin
   X := X + Y
   Put_Line ("X =" & Integer'Image (X))
   if X = 3 then
      Put_Line ("three");
   end if
   return
end Missing_Semicolon;
