with Ada.Text_IO; use Ada.Text_IO;
procedure Access_Results is
   --  A result of an anonymous access type where a named one is expected
   type Acc is access all Integer;
   type Rec is record
      C : Acc;
   end record;
   function F return not null access Integer is (new Integer'(5));
   procedure P (X : Acc) is
   begin
      Put_Line (X.all'Image);
   end P;
   A : Acc := F;
   B : Acc;
   D : Rec;
begin
   Put_Line (A.all'Image);
   B := F;
   Put_Line (B.all'Image);
   D := (C => F);
   Put_Line (D.C.all'Image);
   P (F);
end Access_Results;
