--  P."+" within a user-defined "+" is the predefined one
with Ada.Text_IO; use Ada.Text_IO;
procedure Within_Operator is
   package P is
      type T is new Integer;
      type M is mod 16;
      type A is array (1 .. 3) of Boolean;
      type R is record X : Integer; end record;
   end P;
   function "+" (L, R : P.T) return P.T is (P."+" (P."+" (L, R), 1));
   function "-" (R : P.T) return P.T is (P."-" (P."-" (R), 1));
   function "abs" (R : P.T) return P.T is (P."+" (P."abs" (R), 1));
   function "and" (L, R : P.M) return P.M is (P."xor" (P."and" (L, R), 1));
   function "not" (L : P.A) return P.A is
   begin
      return X : P.A := P."not" (L) do
         X (1) := True;
      end return;
   end "not";
   function "<" (L, R : P.T) return Boolean is (not P."<" (L, R));
   function "=" (L, R : P.R) return Boolean is (L.X mod 10 = R.X mod 10);
   function "&" (L, R : String) return String is (Standard."&" (L, Standard."&" ("-", R)));
   A : P.T := 2; B : P.T := 1;
   X, Y : P.R := (X => 11);
begin
   Y.X := 21;
   Put_Line (P.T'Image (A + B)); Put_Line (P.T'Image (-B)); Put_Line (P.T'Image (abs B));
   Put_Line (P.T'Image (P."+" (A, B)));
   Put_Line (P.M'Image (P.M'(6) and 3));
   Put_Line (Boolean'Image (P.A'(not P.A'(True, True, False)) (1)));
   Put_Line (Boolean'Image (A < B)); Put_Line (Boolean'Image (P."<" (A, B)));
   Put_Line (Boolean'Image (X = Y)); Put_Line (Boolean'Image (P."=" (X, Y)));
   Put_Line (Boolean'Image (X /= Y)); Put_Line (Boolean'Image (P."/=" (X, Y)));
   Put_Line ("a" & "b");
end Within_Operator;
