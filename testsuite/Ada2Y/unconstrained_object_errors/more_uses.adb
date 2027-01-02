--  The aspect Constrained in each place where it is allowed: the comment "Use"
with Ada.Text_IO; use Ada.Text_IO;
procedure More_Uses is
   subtype Flexible is String with Constrained => False;       --  Use
   type Shape is tagged null record;
   type Ptr is access String with Constrained => False;        --  Use
   type Rec is record
      Name : String := "abc" with Constrained => True;         --  Use
   end record;
   V : String := "abc" with Constrained => False;              --  Use
   W : Flexible := "abc";
   procedure Set (X : in out String with Constrained => False) --  Use
   is
   begin
      X := X & "def";
   end Set;
   generic
      X : in out Shape'Class with Constrained => True;         --  Use
   procedure Gen;
   procedure Gen is null;
   P : Ptr := new String'("x");
   R : Rec;
begin
   Set (V);
   Set (W);
   Set (P.all);
   Put_Line (V & " " & W & " " & P.all & " " & R.Name);
end More_Uses;
