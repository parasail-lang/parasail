--  The name of a type is not that of an inherited operation
with Ada.Text_IO; use Ada.Text_IO;
procedure Conversion is
   type Vec is array (Positive range <>) of Integer;
   package P is
      type T is new Integer;
      type V is new Vec;
   end P;
   use type P.T;
   function Sub (L : P.T; R : Natural) return P.T is (L - P.T (R));
   A : P.T := 2;
begin
   Put_Line (P.T'Image (Sub (A, 1)));
end Conversion;
