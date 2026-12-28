--  Literals of access, enumeration, derived and tagged types (4.2.1)
with Ada.Text_IO; use Ada.Text_IO;
procedure Kinds is
   package Pkg is
      type Ptr is access Integer with Integer_Literal => Make;
      function Make (S : String) return Ptr is
        (new Integer'(Integer'Value (S)));

      type Color is (Red, Green, Blue) with Integer_Literal => Make;
      function Make (S : String) return Color is
        (Color'Val (Integer'Value (S)));

      type T1 is record
         X, Y : Integer;
      end record with Integer_Literal => Value;
      function Value (S : String) return T1 is ((0, Integer'Value (S)));

      type T2 is new T1;
      overriding function Value (S : String) return T2 is
        ((1, Integer'Value (S)));

      type T3 is new T1;
   end Pkg;
   use Pkg;
   Yes : constant Boolean := Integer'Value ("1") = 1;
   P : constant Ptr := 12;
   Q : constant Ptr := (if Yes then 13 else 14);
   R : constant Ptr := (if Yes then null else P);
   C : Color := 1;
   A : constant T1 := 5;
   B : constant T2 := 6;
   D : constant T3 := 7;
   E : constant T2 := (if Yes then 8 else 9);
begin
   Put_Line (P.all'Image & Q.all'Image & " " & Boolean'Image (R = null));
   Put_Line (C'Image);
   C := (if Yes then 2 else 0);
   Put_Line (C'Image);
   Put_Line (A.X'Image & A.Y'Image);
   Put_Line (B.X'Image & B.Y'Image);
   Put_Line (D.X'Image & D.Y'Image);
   Put_Line (E.X'Image & E.Y'Image);
end Kinds;
