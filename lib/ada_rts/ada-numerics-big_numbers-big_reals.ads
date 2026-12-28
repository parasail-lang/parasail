--  Ada.Numerics.Big_Numbers.Big_Reals (RM A.5.7)
--
--  A Big_Real is a fraction in lowest terms.  The arithmetic is done by
--  PSC.Rationals.  That gives infinity when dividing by zero, so this package
--  checks for zero first.
--
--  Instead of Put_Image, Image_Function, which is specific to this
--  implementation, gives the function for 'Image and 'Put_Image.  It avoids
--  the dependence on Ada.Strings.Text_Buffers.

with Ada.Numerics.Big_Numbers.Big_Integers;

package Ada.Numerics.Big_Numbers.Big_Reals
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   type Big_Real is private
     with Real_Literal => From_Universal_Image,
          Image_Function => Image_Text;

   function Is_Valid (Arg : Big_Real) return Boolean;

   subtype Valid_Big_Real is Big_Real
     with Dynamic_Predicate => Is_Valid (Valid_Big_Real),
          Predicate_Failure => (raise Program_Error);

   function "/" (Num, Den : Big_Integers.Valid_Big_Integer)
     return Valid_Big_Real;

   function Numerator (Arg : Valid_Big_Real)
     return Big_Integers.Valid_Big_Integer;

   function Denominator (Arg : Valid_Big_Real)
     return Big_Integers.Big_Positive;

   function To_Big_Real (Arg : Big_Integers.Valid_Big_Integer)
     return Valid_Big_Real;

   function To_Real (Arg : Integer) return Valid_Big_Real;

   function "=" (L, R : Valid_Big_Real) return Boolean;
   function "<" (L, R : Valid_Big_Real) return Boolean;
   function "<=" (L, R : Valid_Big_Real) return Boolean;
   function ">" (L, R : Valid_Big_Real) return Boolean;
   function ">=" (L, R : Valid_Big_Real) return Boolean;

   function In_Range (Arg, Low, High : Valid_Big_Real) return Boolean is
     (Low <= Arg and Arg <= High);

   generic
      type Num is digits <>;
   package Float_Conversions is
      function To_Big_Real (Arg : Num) return Valid_Big_Real;
      function From_Big_Real (Arg : Valid_Big_Real) return Num;
   end Float_Conversions;

   generic
      type Num is delta <>;
   package Fixed_Conversions is
      function To_Big_Real (Arg : Num) return Valid_Big_Real;
      function From_Big_Real (Arg : Valid_Big_Real) return Num;
   end Fixed_Conversions;

   generic
      type Num is delta <> digits <>;
   package Decimal_Conversions is
      function To_Big_Real (Arg : Num) return Valid_Big_Real;
      function From_Big_Real (Arg : Valid_Big_Real) return Num;
   end Decimal_Conversions;

   function To_String
     (Arg  : Valid_Big_Real;
      Fore : Field := 2;
      Aft  : Field := 3;
      Exp  : Field := 0) return String;

   function From_String (Arg : String) return Valid_Big_Real;

   function From_Universal_Image (Arg : String) return Valid_Big_Real
     renames From_String;

   function From_Universal_Image (Num, Den : String) return Valid_Big_Real;

   function To_Quotient_String (Arg : Valid_Big_Real) return String;
   function From_Quotient_String (Arg : String) return Valid_Big_Real;

   function "+" (L : Valid_Big_Real) return Valid_Big_Real;
   function "-" (L : Valid_Big_Real) return Valid_Big_Real;
   function "abs" (L : Valid_Big_Real) return Valid_Big_Real;
   function "+" (L, R : Valid_Big_Real) return Valid_Big_Real;
   function "-" (L, R : Valid_Big_Real) return Valid_Big_Real;
   function "*" (L, R : Valid_Big_Real) return Valid_Big_Real;
   function "/" (L, R : Valid_Big_Real) return Valid_Big_Real;
   function "**" (L : Valid_Big_Real; R : Integer) return Valid_Big_Real;
   function Min (L, R : Valid_Big_Real) return Valid_Big_Real;
   function Max (L, R : Valid_Big_Real) return Valid_Big_Real;

private

   subtype Univ is A2X.Core.Univ_Integer.Univ_Integer;
   subtype Univ_String is A2X.Core.Univ_String.Univ_String;

   type Big_Real is record
      Num, Den : Univ := null;
      --  Null, if the object has not been initialized.  Because of the default
      --  expression, the predicate of an uninitialized object is checked.
   end record;

   function Image_Text (Arg : Big_Real) return Univ_String;
   --  Used for 'Image.  The "#" means that the rest is the exact result.

end Ada.Numerics.Big_Numbers.Big_Reals;
