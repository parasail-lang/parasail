with Dups;
with Ada.Text_IO;
with Fails;
procedure In_Elaboration is
begin
   Ada.Text_IO.Put_Line ("not reached" & Fails.X'Image);
end In_Elaboration;
