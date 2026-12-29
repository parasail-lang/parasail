--  An inherited operation is hidden by a local one
with Ada.Text_IO; use Ada.Text_IO;
procedure Hidden is
   package X is
      type T is new Integer;
      function "+" (L, R : T) return T;
      function F (R : T) return T;
   end X;
   package body X is
      function "+" (L, R : T) return T is (1);
      function F (R : T) return T is (1);
   end X;
   package P is
      type D is new X.T;
   end P;
   procedure Test is
      function "+" (L, R : P.D) return P.D is (2);
      function F (R : P.D) return P.D is (2);
      A : P.D := 1;
   begin
      Put_Line (P.D'Image (F (A)));
      Put_Line (P.D'Image (A + A));
   end Test;
begin
   Test;
end Hidden;
