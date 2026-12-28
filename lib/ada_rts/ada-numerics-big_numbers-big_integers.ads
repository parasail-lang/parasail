--  Ada.Numerics.Big_Numbers.Big_Integers (RM A.5.6)
--
--  A Big_Integer is a Univ_Integer, so all the arithmetic is done by
--  PSC.Univ_Integers.  A result with more than about 4,670 decimal digits
--  raises Storage_Error.
--
--  Instead of Put_Image, Image_Function, which is specific to this
--  implementation, gives the function for 'Image and 'Put_Image.  It avoids
--  the dependence on Ada.Strings.Text_Buffers.

package Ada.Numerics.Big_Numbers.Big_Integers
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   type Big_Integer is private
     with Integer_Literal => From_Universal_Image,
          Image_Function => Image_Text;

   function Is_Valid (Arg : Big_Integer) return Boolean;

   subtype Valid_Big_Integer is Big_Integer
     with Dynamic_Predicate => Is_Valid (Valid_Big_Integer),
          Predicate_Failure => (raise Program_Error);

   function "=" (L, R : Valid_Big_Integer) return Boolean;
   function "<" (L, R : Valid_Big_Integer) return Boolean;
   function "<=" (L, R : Valid_Big_Integer) return Boolean;
   function ">" (L, R : Valid_Big_Integer) return Boolean;
   function ">=" (L, R : Valid_Big_Integer) return Boolean;

   function To_Big_Integer (Arg : Integer) return Valid_Big_Integer;

   subtype Big_Positive is Big_Integer
     with Dynamic_Predicate =>
            (if Is_Valid (Big_Positive) then Big_Positive > 0),
          Predicate_Failure => (raise Constraint_Error);

   subtype Big_Natural is Big_Integer
     with Dynamic_Predicate =>
            (if Is_Valid (Big_Natural) then Big_Natural >= 0),
          Predicate_Failure => (raise Constraint_Error);

   function In_Range (Arg, Low, High : Valid_Big_Integer) return Boolean is
     (Low <= Arg and Arg <= High);

   function To_Integer (Arg : Valid_Big_Integer) return Integer;

   generic
      type Int is range <>;
   package Signed_Conversions is
      function To_Big_Integer (Arg : Int) return Valid_Big_Integer;
      function From_Big_Integer (Arg : Valid_Big_Integer) return Int;
   end Signed_Conversions;

   generic
      type Int is mod <>;
   package Unsigned_Conversions is
      function To_Big_Integer (Arg : Int) return Valid_Big_Integer;
      function From_Big_Integer (Arg : Valid_Big_Integer) return Int;
   end Unsigned_Conversions;

   function To_String
     (Arg : Valid_Big_Integer; Width : Field := 0; Base : Number_Base := 10)
      return String;

   function From_String (Arg : String) return Valid_Big_Integer;

   function From_Universal_Image (Arg : String) return Valid_Big_Integer
     renames From_String;

   function "+" (L : Valid_Big_Integer) return Valid_Big_Integer;
   function "-" (L : Valid_Big_Integer) return Valid_Big_Integer;
   function "abs" (L : Valid_Big_Integer) return Valid_Big_Integer;
   function "+" (L, R : Valid_Big_Integer) return Valid_Big_Integer;
   function "-" (L, R : Valid_Big_Integer) return Valid_Big_Integer;
   function "*" (L, R : Valid_Big_Integer) return Valid_Big_Integer;
   function "/" (L, R : Valid_Big_Integer) return Valid_Big_Integer;
   function "mod" (L, R : Valid_Big_Integer) return Valid_Big_Integer;
   function "rem" (L, R : Valid_Big_Integer) return Valid_Big_Integer;
   function "**" (L : Valid_Big_Integer; R : Natural)
     return Valid_Big_Integer;
   function Min (L, R : Valid_Big_Integer) return Valid_Big_Integer;
   function Max (L, R : Valid_Big_Integer) return Valid_Big_Integer;

   function Greatest_Common_Divisor
     (L, R : Valid_Big_Integer) return Big_Positive;

private

   subtype Univ is A2X.Core.Univ_Integer.Univ_Integer;

   type Big_Integer is record
      Value : Univ := null;
      --  Null, if the object has not been initialized.  Because of the default
      --  expression, the predicate of an uninitialized object is checked.
   end record;

   function Image_Text (Arg : Big_Integer)
     return A2X.Core.Univ_String.Univ_String;
   --  Used for 'Image.  The "#" means that the rest is the exact result.

   function Val (Arg : Big_Integer) return Univ;
   --  Return the value, or raise Program_Error if there is none

   function From_Val (Arg : Univ) return Big_Integer is (Value => Arg);

end Ada.Numerics.Big_Numbers.Big_Integers;
