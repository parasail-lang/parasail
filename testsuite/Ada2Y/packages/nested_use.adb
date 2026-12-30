--  A use clause can name a package through another use clause
with Ada.Text_IO; use Ada.Text_IO;
procedure Nested_Use is
   package Dom is
      package Tree is
         type Cursor is new Integer;
         function Next (C : Cursor) return Cursor is (C + 1);
      end Tree;
   end Dom;
   package Inst is
      use Dom; use Tree;
      X : Cursor := 3;
   end Inst;
   use Dom, Inst;
   use Tree;
   Y : Cursor := Next (X);
begin
   Put_Line (Y'Image);
   declare
      use Tree;
   begin
      Put_Line (Next (Y)'Image);
   end;
end Nested_Use;
