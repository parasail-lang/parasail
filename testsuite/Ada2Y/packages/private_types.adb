--  Private types with operators, contracts, and constants completed later
with Ada.Text_IO; use Ada.Text_IO;
procedure Private_Types is
   package Fractions is
      type Fraction is private;
      One : constant Fraction;
      function "/" (N, D : Integer) return Fraction with Pre => D /= 0;
      function "+" (L, R : Fraction) return Fraction;
      function "*" (L, R : Fraction) return Fraction;
      overriding function "=" (L, R : Fraction) return Boolean;
      function Image (F : Fraction) return String;
   private
      type Fraction is record
         Num : Integer;
         Den : Positive := 1;
      end record;
      One : constant Fraction := (1, 1);
      function Image (F : Fraction) return String is
        (F.Num'Image & "/" & F.Den'Image);
   end Fractions;

   package body Fractions is
      function "/" (N, D : Integer) return Fraction is
        (if D > 0 then (N, D) else (-N, -D));
      function "+" (L, R : Fraction) return Fraction is
        ((L.Num * R.Den + R.Num * L.Den) / (L.Den * R.Den));
      function "*" (L, R : Fraction) return Fraction is
        ((L.Num * R.Num) / (L.Den * R.Den));
      function "=" (L, R : Fraction) return Boolean is
        (L.Num * R.Den = R.Num * L.Den);
   end Fractions;

   use Fractions;
   F : Fraction := 1 / 2;
begin
   Put_Line (Image (F + 1 / 3));
   F := F * (2 / (-3));
   Put_Line (Image (F) & Boolean'Image (F = 1 / (-3)));
   Put_Line (Boolean'Image (F + 4 / 3 = One));
end Private_Types;
