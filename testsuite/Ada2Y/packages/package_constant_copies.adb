--  Local constants that are copies of constants of packages
with Integer_Constants; with Copied_Constants; with Ada.Text_IO; use Ada.Text_IO;
procedure Package_Constant_Copies is
   T : constant Integer := Copied_Constants.C;
   U : constant Duration := Copied_Constants.D;
   V : constant Integer_Constants.T := Copied_Constants.E;
   W : constant String := Copied_Constants.S;
begin
   Put_Line (T'Image & Boolean'Image (U = 0.4) & V'Image & W);
end Package_Constant_Copies;
