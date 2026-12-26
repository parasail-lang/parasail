--  A renaming that completes a declaration, after a call

with Ada.Text_IO; use Ada.Text_IO;
procedure Renaming_Body is
   procedure Show (N : Integer);
   procedure Twice (N : Integer) is begin Show (N); Show (N); end Twice;
   procedure Real_Show (N : Integer) is begin Put_Line (N'Image); end Real_Show;
   procedure Show (N : Integer) renames Real_Show;
begin
   Twice (3);
end Renaming_Body;
