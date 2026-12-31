with Ada.Text_IO; use Ada.Text_IO;
procedure Use_Visible is
   package Visible is
      procedure Show (N : Integer);
      function F (N : Integer) return String;
   end Visible;
   package body Visible is
      procedure Show (N : Integer) is begin Put_Line ("visible" & N'Image); end Show;
      function F (N : Integer) return String is ("visible F");
      procedure Inside is begin Show (0); end Inside;
   begin
      Inside; Put_Line (F (1));
   end Visible;
   use Visible;
   procedure Show (N : Integer) is begin Put_Line ("local" & N'Image); end Show;
   function F (N : Integer) return String is ("local F");
begin
   Show (1); Put_Line (F (1)); Use_Visible.Show (2); Put_Line (Use_Visible.F (1)); Visible.Show (3); Put_Line (Visible.F (1));
end Use_Visible;
