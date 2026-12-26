--  Renamings that complete the declarations of a package, after calls

with Ada.Text_IO; use Ada.Text_IO;
procedure Renaming_Bodies is
   package P is
      procedure Show (N : Integer);
      function Twice (N : Integer) return Integer;
      procedure Both (N : Integer);
   end P;
   package body P is
      procedure Both (N : Integer) is begin Show (Twice (N)); end Both;
      procedure Real_Show (N : Integer) is begin Put_Line (N'Image); end Real_Show;
      procedure Show (N : Integer) renames Real_Show;
      function Double (N : Integer) return Integer is (2 * N);
      function Twice (N : Integer) return Integer renames Double;
   end P;
begin
   P.Both (3); P.Show (P.Twice (1));
end Renaming_Bodies;
