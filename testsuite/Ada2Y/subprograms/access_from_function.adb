with Ada.Text_IO; use Ada.Text_IO;
--  F.all (X) calls the subprogram that the function F returns
procedure Access_From_Function is
   type Action is access procedure (A : in out Integer; B : Integer);
   type Func is access function (A : Integer) return Integer;
   type Names is access all String;
   procedure Add (A : in out Integer; B : Integer) is begin A := A + B; end Add;
   function Twice (A : Integer) return Integer is (2 * A);
   function Get return Action is (Add'Unrestricted_Access);
   function Get_F return Func is (Twice'Unrestricted_Access);
   function Opt (N : Integer := 1) return Func is (Twice'Unrestricted_Access);
   N : aliased String := "abc";
   function Name return Names is (N'Unrestricted_Access);
   X : Integer := 3;
begin
   Get.all (X, 2);
   Put_Line (X'Image);
   Put_Line (Integer'Image (Get_F.all (4)));
   Put_Line (Integer'Image (Opt.all (5)));
   Put_Line (Integer'Image (Opt (3).all (6)));
   Put_Line ("" & Name.all (2));
end Access_From_Function;
