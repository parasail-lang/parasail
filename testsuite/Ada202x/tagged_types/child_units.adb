with Ada.Text_IO; use Ada.Text_IO;
with Boxes.Lids, Boxes.Total; use Boxes;
procedure Child_Units is
   A : constant Box := Make (3);
   B : Lids.Lidded_Box := Lids.Make (4);
begin
   Put_Line (Integer'Image (Total (A, B)));
   B.Close;
   Put_Line (Integer'Image (Boxes.Total (A, B)) & Boolean'Image (B.Is_Open));
end Child_Units;
