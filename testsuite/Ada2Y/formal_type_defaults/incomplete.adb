--  A default for a formal incomplete type, RM 12.5 (2.2/5)
with Ada.Text_IO; use Ada.Text_IO;
procedure Incomplete is
   type Node is record
      Value : Integer := 3;
   end record;
   generic
      type T or use Node;
      type U;
   package Pointers is
      type T_Ptr is access T;
      type U_Ptr is access U;
   end Pointers;
   package P is new Pointers (U => String);
   X : P.T_Ptr := new Node;
   Y : P.U_Ptr := new String'("abc");
begin
   Put_Line (X.Value'Image & " " & Y.all);
end Incomplete;
