--  A child unit sees the full view of a private type of its parent
with Ada.Text_IO; use Ada.Text_IO;
with Par.Kid; use Par;
procedure Children is
   package Loc is new Kid.G;
   X : T := Mk (4);
   Y : L;
   task type W; 
   task body W is Z : T := Loc.Next (X); begin Put_Line (Img (Z)); end W;
begin
   declare A : W; begin null; end;
   Put_Line (Img (Kid.Twice (X)) & Kid.Get (Y)'Image & Img (Kid.Nine) & Img (Loc.Next (Loc.Next (Mk (8)))));
   Put_Line (Kid.Img (Kid.Mk));
end Children;
