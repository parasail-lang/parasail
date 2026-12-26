--  Rational numbers in lowest terms, with user-defined operators

package Rationals is

   type Rational is private;

   function "/" (Num, Den : Integer) return Rational
     with Pre => Den /= 0;

   function Numerator (R : Rational) return Integer;
   function Denominator (R : Rational) return Positive;

   function "+" (Left, Right : Rational) return Rational;
   function "-" (Left, Right : Rational) return Rational;
   function "*" (Left, Right : Rational) return Rational;
   function "/" (Left, Right : Rational) return Rational
     with Pre => Numerator (Right) /= 0;

   overriding function "=" (Left, Right : Rational) return Boolean;
   function "<" (Left, Right : Rational) return Boolean;

   function Image (R : Rational) return String;

   Zero : constant Rational;
   One  : constant Rational;

private
   type Rational is record
      Num : Integer := 0;
      Den : Positive := 1;
   end record;

   function Numerator (R : Rational) return Integer is (R.Num);
   function Denominator (R : Rational) return Positive is (R.Den);

   Zero : constant Rational := (Num => 0, Den => 1);
   One  : constant Rational := (Num => 1, Den => 1);
end Rationals;
