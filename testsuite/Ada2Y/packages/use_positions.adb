with Ada.Text_IO; use Ada.Text_IO;
with Int_Vectors;
with Positions;
procedure Use_Positions is
   procedure Show (C : Positions.Cursor) is
   begin
      Put (Positions.Image (C));
   end Show;
   V : Int_Vectors.Vector;
begin
   Show (Positions.First);
   Positions.Iterate (Show'Access);
   New_Line;
   V.Append (3);
   V.Append (4);
   for X of V loop
      Put (Integer'Image (X));
   end loop;
   New_Line;
end Use_Positions;
