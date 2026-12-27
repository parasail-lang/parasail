with Ada.Text_IO; use Ada.Text_IO;
with Kinds;       use Kinds;
procedure Use_Kinds is
   function Double is new Twice (Integer);
begin
   Draw_All (Shape'(Side => 3));
   Put_Line (Total_Drawn'Image);
   Draw_All (Square'(Side => 3));
   Put_Line (Natural'Image (Read (Total_Drawn'Access)));
   Put_Line (Integer'Image (Double (21)));
end Use_Kinds;
