with Ada.Text_IO; use Ada.Text_IO;
procedure Null_Access is
   type Node is record V : Integer; end record;
   function Val (L : access Node) return Integer is
   begin
      return L.V;
   end Val;
   function Nul (L : access Node) return Boolean is
   begin
      return L = null;
   end Nul;
begin
   Put_Line (Val (new Node'(V => 3))'Image);
   Put_Line (Boolean'Image (Nul (null)));
end Null_Access;
