--  Conditional expressions with literals of different kinds.  Each dependent
--  expression has the expected type (4.5.7), so these are legal, but GNAT 15
--  rejects them.
with Ada.Text_IO; use Ada.Text_IO;
procedure Mixed is
   package Pkg is
      type Number is record
         Kind, Length : Integer;
      end record
        with Integer_Literal => From_Int, Real_Literal => From_Real,
             String_Literal => From_String;
      function From_Int (S : String) return Number is ((1, S'Length));
      function From_Real (S : String) return Number is ((2, S'Length));
      function From_String (S : Wide_Wide_String) return Number is
        ((3, S'Length));

      type Ptr is access Integer with Integer_Literal => Make;
      function Make (S : String) return Ptr is
        (new Integer'(Integer'Value (S)));
   end Pkg;
   use Pkg;
   Yes : constant Boolean := Integer'Value ("1") = 1;
   N : Number := (if Yes then 8 else 9.0);
   P : constant Ptr := (if Yes then 13 else null);
   Q : constant Ptr := (if Yes then null else 14);
   procedure Show (N : Number) is
   begin
      Put_Line (N.Kind'Image & N.Length'Image);
   end Show;
begin
   Show (N);
   N := (if Yes then 9.25 else 8);
   Show (N);
   N := (case Yes is when True => "four", when False => 2);
   Show (N);
   Put_Line (P.all'Image & " " & Boolean'Image (Q = null));
end Mixed;
