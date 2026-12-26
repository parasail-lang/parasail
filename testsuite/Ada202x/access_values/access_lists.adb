with Ada.Text_IO; use Ada.Text_IO;
procedure Access_Lists is
   type Node;
   type Link is access Node;
   type Node is record V : Integer; Next : Link; end record;
   function Sum (L : access Node) return Integer is
     (if L = null then 0 else L.V + Sum (L.Next));
   procedure Q (L : not null access constant Integer) is
   begin
      Put_Line (L.all'Image);
   end Q;
   K : aliased constant Integer := 6;
   type Rec is record A : aliased Integer := 8; end record;
   R : aliased Rec;
begin
   Put_Line (Sum (new Node'(3, new Node'(4, null)))'Image);
   Q (K'Access); Q (R.A'Access);
end Access_Lists;
