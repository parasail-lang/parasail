with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
procedure Loop_In_Default is
   package V is new Ada.Containers.Vectors (Positive, Integer);
   procedure Q (W : V.Vector := [for I in 1 .. 3 => I]) is
   begin Put_Line (W.Length'Image); end Q;
begin
   Q; Q;
end Loop_In_Default;
