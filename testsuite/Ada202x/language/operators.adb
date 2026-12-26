--  Operators of private types

with Ada.Text_IO; use Ada.Text_IO;
procedure Operators is
   package M is
      type T is private;
      Z : constant T;
      function "or" (L, R : T) return T;
      function "-" (L, R : T) return T;
      function "not" (R : T) return T;
      function "<=" (L, R : T) return Boolean;
      function To (X : Integer) return T;
      function V (X : T) return Integer;
   private
      type T is record
         X : Integer := 0;
      end record;
      Z : constant T := (X => 0);
   end M;
   package body M is
      function "or" (L, R : T) return T is ((X => L.X + R.X));
      function "-" (L, R : T) return T is ((X => L.X - R.X));
      function "not" (R : T) return T is ((X => -R.X));
      function "<=" (L, R : T) return Boolean is (L.X <= R.X);
      function To (X : Integer) return T is ((X => X));
      function V (X : T) return Integer is (X.X);
   end M;
   use type M.T;
   A, B, C : M.T;
begin
   A := M.To (3);
   B := M.To (4);
   C := A - B;
   Put_Line (M.V (C)'Image);
   Put_Line (Boolean'Image (A <= B));
   C := not A;
   Put_Line (M.V (C)'Image);
   C := A or B;
   Put_Line (M.V (C)'Image);
   C := M."or" (A, B);
   Put_Line (M.V (C)'Image);
end Operators;
