package body Rationals is

   function GCD (A, B : Natural) return Natural is
     (if B = 0 then A else GCD (B, A mod B));

   function "/" (Num, Den : Integer) return Rational is
      Common : constant Positive :=
        Integer'Max (1, GCD (abs Num, abs Den));
      Sign : constant Integer := (if Den < 0 then -1 else 1);
   begin
      return (Num => Sign * Num / Common, Den => abs Den / Common);
   end "/";

   function "+" (Left, Right : Rational) return Rational is
     ((Left.Num * Right.Den + Right.Num * Left.Den) / (Left.Den * Right.Den));

   function "-" (Left, Right : Rational) return Rational is
     ((Left.Num * Right.Den - Right.Num * Left.Den) / (Left.Den * Right.Den));

   function "*" (Left, Right : Rational) return Rational is
     ((Left.Num * Right.Num) / (Left.Den * Right.Den));

   function "/" (Left, Right : Rational) return Rational is
     ((Left.Num * Right.Den) / (Left.Den * Right.Num));

   function "=" (Left, Right : Rational) return Boolean is
     (Left.Num = Right.Num and then Left.Den = Right.Den);

   function "<" (Left, Right : Rational) return Boolean is
     (Left.Num * Right.Den < Right.Num * Left.Den);

   function Trimmed (S : String) return String is
     (if S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);

   function Image (R : Rational) return String is
     (Trimmed (R.Num'Image)
      & (if R.Den = 1 then "" else "/" & Trimmed (R.Den'Image)));

end Rationals;
