--  Every use of AI22-0148-3 in this unit has the comment "Use"
with Ada.Text_IO;
procedure Uses is
   type Value (Len : Natural) is null record;
   S : String;                                 --  Use
   T : String := "abc";
   U : array (Positive range <>) of Integer;   --  Use
   type Rec is record
      C1 : String;                             --  Use
      C2 : Value := (Len => 1);                --  Use
      C3 : String (1 .. 3) := "abc";
   end record;
   R : Rec;
   type Names is array (1 .. 2) of String;     --  Use
   N : Names;
begin
   S := T;
   Ada.Text_IO.Put_Line (S & R.C1 & N (1) & U'Length'Image);
end Uses;
