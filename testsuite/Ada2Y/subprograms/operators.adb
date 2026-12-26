--  User-defined operators, and functions that return arrays
with Ada.Text_IO; use Ada.Text_IO;
procedure Operators is
   type Vector is array (Positive range <>) of Integer;

   function "+" (L, R : Vector) return Vector is
      Result : Vector (L'Range);
   begin
      for I in L'Range loop
         Result (I) := L (I) + R (I - L'First + R'First);
      end loop;
      return Result;
   end "+";

   function "*" (L, R : Vector) return Integer is
      Sum : Integer := 0;
   begin
      for I in L'Range loop
         Sum := Sum + L (I) * R (I - L'First + R'First);
      end loop;
      return Sum;
   end "*";

   function "*" (L : Integer; R : Vector) return Vector is
     [for I in R'Range => L * R (I)];
   function "-" (R : Vector) return Vector is ((-1) * R);

   type Money is range 0 .. 10_000;
   function "&" (S : String; M : Money) return String is
     (S & M'Image & " dollars");

   procedure Show (V : Vector) is
   begin
      for X of V loop Put (X'Image); end loop;
      New_Line;
   end Show;

   U : constant Vector := (1, 2, 3);
   V : constant Vector (11 .. 13) := (4, 5, 6);
begin
   Show (U + V);
   Show (-(2 * U + V));
   Put_Line (Integer'Image (U * V) & Integer'Image ("*" (U, U)));
   Put_Line ("It costs" & Money'(25));
end Operators;
