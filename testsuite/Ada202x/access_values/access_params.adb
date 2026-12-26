with Ada.Text_IO; use Ada.Text_IO;
procedure Access_Params is
   procedure Bump (P : access Integer) is
   begin
      P.all := P.all + 1;
   end Bump;
   type Ptr is access all Integer;
   N : aliased Integer := 41;
   Q : Ptr := N'Access;
begin
   Bump (N'Access); Put_Line (N'Image);
   Bump (Q); Put_Line (N'Image);
   Bump (new Integer'(3));
end Access_Params;
