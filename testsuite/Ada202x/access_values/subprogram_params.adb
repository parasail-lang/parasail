with Ada.Text_IO; use Ada.Text_IO;
procedure Subprogram_Params is
   type Fn is access function (X : Integer) return Integer;
   Base : Integer := 5;
   function Add (X : Integer) return Integer is (Base + X);
   procedure Hi is begin Put_Line ("hi"); end Hi;
   procedure Apply (F : Fn; P : access procedure) is
      N : Integer := F.all (4);
   begin
      Put_Line (N'Image); P.all;
   end Apply;
begin
   Apply (Add'Access, Hi'Access);
end Subprogram_Params;
