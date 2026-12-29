with Ada.Text_IO; use Ada.Text_IO;
with Pk;
procedure Allowed is
   package Gi is new Pk.G;
   X : Pk.R;
   Y : Pk.A;
   Z : Pk.Priv := Pk.Inner.F;
begin
   Put_Line (Pk.Pos'Image & Pk.Pos (Z)'Image & Pk.Pos (Pk.Next)'Image);
   Pk.Set (Z);
   Put_Line (Pk.Pos (Z)'Image & X.N'Image & Y (1).N'Image
     & Gi.Both'Image & Pk.Make.D'Image);
end Allowed;
