with Ada.Text_IO; use Ada.Text_IO;
procedure Parentheses is
   type Vector is array (1 .. 3 of Integer;
   V : Vector := (1, 2, 3;
   N : Integer;
begin
   N := (V (1) + V (2)) * V (3));
   Put_Line (Integer'Image (N);
   Put_Line ("done"));
   if (N > 1 then
      N := 1;
   end if;
end Parentheses;
