with Ada.Numerics.Big_Numbers.Big_Integers.Values;
package body Ada.Numerics.Big_Numbers.Big_Reals is

   subtype Univ_Real is A2X.Core.Univ_Real.Univ_Real;

   ---------------------------------
   -- Operations of PSC.Rationals --
   ---------------------------------

   --  These must match interpreter/psc-interpreter-rational_builtins.adb

   Op_Make     : constant := 0;
   Op_Add      : constant := 1;
   Op_Subtract : constant := 2;
   Op_Multiply : constant := 3;
   Op_Divide   : constant := 4;
   Op_Power    : constant := 5;

   Nearest     : constant := 0;
   Toward_Zero : constant := 1;

   procedure Rational_Operation
     (Op : Integer; Left_Num, Left_Den, Right_Num, Right_Den : Univ;
      Num, Den : in out Univ)
     with Import, External_Name => "#rational_operation";

   function Rational_Compare
     (Left_Num, Left_Den, Right_Num, Right_Den : Univ) return Integer
     with Import, External_Name => "#rational_compare";

   function Rational_To_Integer (Rounding : Integer; Num, Den : Univ)
     return Univ
     with Import, External_Name => "#rational_to_integer";

   procedure Real_To_Rational
     (Real : Univ_Real; Is_Simplest : Integer; Num, Den : in out Univ)
     with Import, External_Name => "#real_to_rational";

   function Rational_To_Real (Num, Den : Univ) return Univ_Real
     with Import, External_Name => "#rational_to_real";

   procedure Rational_Value
     (Str : Univ_String; Num, Den : in out Univ)
     with Import, External_Name => "#rational_value";

   function Rational_Image (Num, Den : Univ; Fore, Aft, Exp : Integer)
     return Univ_String
     with Import, External_Name => "#rational_image";

   function Operation
     (Op : Integer; Left_Num, Left_Den, Right_Num, Right_Den : Univ)
      return Big_Real
   is
      Result : Big_Real;
   begin
      Rational_Operation
        (Op, Left_Num, Left_Den, Right_Num, Right_Den,
         Result.Num, Result.Den);
      return Result;
   end Operation;

   ------------
   -- Checks --
   ------------

   function Is_Valid (Arg : Big_Real) return Boolean is
     (not (Arg.Den = null));

   procedure Check (Arg : Big_Real) is
   begin
      if Arg.Den = null then
         raise Program_Error with "Big_Real is not valid";
      end if;
   end Check;

   procedure Check_Divisor (Arg : Univ) is
   begin
      if Arg = 0 then
         raise Constraint_Error with "divide by zero";
      end if;
   end Check_Divisor;

   function Compare (L, R : Big_Real) return Integer is
   begin
      Check (L);
      Check (R);
      return Rational_Compare (L.Num, L.Den, R.Num, R.Den);
   end Compare;

   function Combine (Op : Integer; L, R : Big_Real) return Big_Real is
   begin
      Check (L);
      Check (R);
      return Operation (Op, L.Num, L.Den, R.Num, R.Den);
   end Combine;

   ------------------
   -- Big_Integers --
   ------------------

   function "/" (Num, Den : Big_Integers.Valid_Big_Integer)
     return Valid_Big_Real is
      N : constant Univ := Big_Integers.Values.Value_Of (Num);
      D : constant Univ := Big_Integers.Values.Value_Of (Den);
   begin
      Check_Divisor (D);
      return Operation (Op_Make, N, D, 0, 1);
   end "/";

   function Numerator (Arg : Valid_Big_Real)
     return Big_Integers.Valid_Big_Integer is
   begin
      Check (Arg);
      return Big_Integers.Values.To_Big_Integer (Arg.Num);
   end Numerator;

   function Denominator (Arg : Valid_Big_Real)
     return Big_Integers.Big_Positive is
   begin
      Check (Arg);
      return Big_Integers.Values.To_Big_Integer (Arg.Den);
   end Denominator;

   function To_Big_Real (Arg : Big_Integers.Valid_Big_Integer)
     return Valid_Big_Real is
     (Num => Big_Integers.Values.Value_Of (Arg), Den => 1);

   function To_Real (Arg : Integer) return Valid_Big_Real is
     (Num => Integer'Pos (Arg), Den => 1);

   -----------------
   -- Comparisons --
   -----------------

   function "=" (L, R : Valid_Big_Real) return Boolean is
     (Compare (L, R) = 0);
   function "<" (L, R : Valid_Big_Real) return Boolean is
     (Compare (L, R) < 0);
   function "<=" (L, R : Valid_Big_Real) return Boolean is
     (Compare (L, R) <= 0);
   function ">" (L, R : Valid_Big_Real) return Boolean is
     (Compare (L, R) > 0);
   function ">=" (L, R : Valid_Big_Real) return Boolean is
     (Compare (L, R) >= 0);

   -------------------------------
   -- Conversions of real types --
   -------------------------------

   package body Float_Conversions is

      function To_Univ (Arg : Num) return Univ_Real
        with Import, External_Name => "#identity";
      function From_Univ (Arg : Univ_Real) return Num
        with Import, External_Name => "#identity";

      function To_Big_Real (Arg : Num) return Valid_Big_Real is
         Result : Big_Real;
      begin
         Real_To_Rational (To_Univ (Arg), 0, Result.Num, Result.Den);
         Check_Divisor (Result.Den);  --  Arg is not finite
         return Result;
      end To_Big_Real;

      function From_Big_Real (Arg : Valid_Big_Real) return Num is
      begin
         if not In_Range
           (Arg, To_Big_Real (Num'First), To_Big_Real (Num'Last))
         then
            raise Constraint_Error with "Big_Real is not in range";
         end if;
         return From_Univ (Rational_To_Real (Arg.Num, Arg.Den));
      end From_Big_Real;

   end Float_Conversions;

   package body Fixed_Conversions is

      function Units (Arg : Num) return Univ
        with Import, External_Name => "#identity";
      function From_Units (Arg : Univ) return Num
        with Import, External_Name => "#identity";
      --  A value is represented by a multiple of the small

      function Small return Big_Real is
      --  Return the exact value of the small
         Result : Big_Real;
      begin
         Real_To_Rational (Num'Small, 1, Result.Num, Result.Den);
         return Result;
      end Small;

      function To_Big_Real (Arg : Num) return Valid_Big_Real is
         Unit : constant Big_Real := Small;
      begin
         return Operation (Op_Multiply, Unit.Num, Unit.Den, Units (Arg), 1);
      end To_Big_Real;

      function From_Big_Real (Arg : Valid_Big_Real) return Num is
         Unit : constant Big_Real := Small;
         Scaled : Big_Real;
      begin
         if not In_Range
           (Arg, To_Big_Real (Num'First), To_Big_Real (Num'Last))
         then
            raise Constraint_Error with "Big_Real is not in range";
         end if;
         Scaled := Operation
           (Op_Divide, Arg.Num, Arg.Den, Unit.Num, Unit.Den);
         return From_Units
           (Rational_To_Integer (Nearest, Scaled.Num, Scaled.Den));
      end From_Big_Real;

   end Fixed_Conversions;

   package body Decimal_Conversions is

      function Units (Arg : Num) return Univ
        with Import, External_Name => "#identity";
      function From_Units (Arg : Univ) return Num
        with Import, External_Name => "#identity";
      --  A value is represented by a multiple of the small

      function Small return Big_Real is
      --  Return the exact value of the small
         Result : Big_Real;
      begin
         Real_To_Rational (Num'Small, 1, Result.Num, Result.Den);
         return Result;
      end Small;

      function To_Big_Real (Arg : Num) return Valid_Big_Real is
         Unit : constant Big_Real := Small;
      begin
         return Operation (Op_Multiply, Unit.Num, Unit.Den, Units (Arg), 1);
      end To_Big_Real;

      function From_Big_Real (Arg : Valid_Big_Real) return Num is
         Unit : constant Big_Real := Small;
         Scaled : Big_Real;
      begin
         if not In_Range
           (Arg, To_Big_Real (Num'First), To_Big_Real (Num'Last))
         then
            raise Constraint_Error with "Big_Real is not in range";
         end if;
         Scaled := Operation
           (Op_Divide, Arg.Num, Arg.Den, Unit.Num, Unit.Den);
         return From_Units
           (Rational_To_Integer (Toward_Zero, Scaled.Num, Scaled.Den));
      end From_Big_Real;

   end Decimal_Conversions;

   ----------------------------
   -- Conversions of strings --
   ----------------------------

   function To_String
     (Arg  : Valid_Big_Real;
      Fore : Field := 2;
      Aft  : Field := 3;
      Exp  : Field := 0) return String is
   begin
      Check (Arg);
      return Standard."from_univ"
        (Rational_Image (Arg.Num, Arg.Den, Fore, Aft, Exp));
   end To_String;

   function Image_Text (Arg : Big_Real) return Univ_String is
     (Standard."to_univ" ("#" & To_String (Arg)));

   function From_String (Arg : String) return Valid_Big_Real is
      Result : Big_Real;
   begin
      Rational_Value (Standard."to_univ" (Arg), Result.Num, Result.Den);
      if Result.Den = null then
         raise Constraint_Error with "bad input for a Big_Real";
      end if;
      return Result;
   end From_String;

   function From_Universal_Image (Num, Den : String)
     return Valid_Big_Real is
     (Big_Integers.From_Universal_Image (Num)
        / Big_Integers.From_Universal_Image (Den));

   function To_Quotient_String (Arg : Valid_Big_Real) return String is
     (Big_Integers.To_String (Numerator (Arg)) & " / "
        & Big_Integers.To_String (Denominator (Arg)));

   function From_Quotient_String (Arg : String) return Valid_Big_Real is
   begin
      for I in Arg'Range loop
         if Arg (I) = '/' then
            return Big_Integers.From_String (Arg (Arg'First .. I - 1))
              / Big_Integers.From_String (Arg (I + 1 .. Arg'Last));
         end if;
      end loop;
      raise Constraint_Error with "no slash in a quotient";
   end From_Quotient_String;

   ----------------
   -- Arithmetic --
   ----------------

   function "+" (L : Valid_Big_Real) return Valid_Big_Real is
   begin
      Check (L);
      return L;
   end "+";

   function "-" (L : Valid_Big_Real) return Valid_Big_Real is
   begin
      Check (L);
      return (Num => -L.Num, Den => L.Den);
   end "-";

   function "abs" (L : Valid_Big_Real) return Valid_Big_Real is
   begin
      Check (L);
      return (Num => abs L.Num, Den => L.Den);
   end "abs";

   function "+" (L, R : Valid_Big_Real) return Valid_Big_Real is
     (Combine (Op_Add, L, R));
   function "-" (L, R : Valid_Big_Real) return Valid_Big_Real is
     (Combine (Op_Subtract, L, R));
   function "*" (L, R : Valid_Big_Real) return Valid_Big_Real is
     (Combine (Op_Multiply, L, R));

   function "/" (L, R : Valid_Big_Real) return Valid_Big_Real is
   begin
      Check (R);
      Check_Divisor (R.Num);
      return Combine (Op_Divide, L, R);
   end "/";

   function "**" (L : Valid_Big_Real; R : Integer) return Valid_Big_Real is
   begin
      Check (L);
      if R < 0 then
         Check_Divisor (L.Num);
      end if;
      return Operation (Op_Power, L.Num, L.Den, Integer'Pos (R), 1);
   end "**";

   function Min (L, R : Valid_Big_Real) return Valid_Big_Real is
     (if L <= R then L else R);
   function Max (L, R : Valid_Big_Real) return Valid_Big_Real is
     (if L >= R then L else R);

end Ada.Numerics.Big_Numbers.Big_Reals;
