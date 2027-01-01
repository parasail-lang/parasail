with Ada.Text_IO; use Ada.Text_IO;
with Shapes; use Shapes;
--  The same with controlled objects: what is finalized and adjusted
procedure Controlled is
   procedure Copy (To : in out Tracked'Class; From : Tracked) is
   begin
      Tracked (To) := From;
      Put_Line ("copied");
   end Copy;
   procedure Copy_Wide (To : in out Tracked'Class; From : Tracked'Class) is
   begin
      To := From;
      Put_Line ("copied");
   end Copy_Wide;
   A, B : Tracked;
begin
   A.Id := 1;
   B.Id := 2;
   Copy (A, B);
   Put_Line ("A" & A.Id'Image);
   Copy_Wide (B, A);
   Put_Line ("B" & B.Id'Image);
end Controlled;
