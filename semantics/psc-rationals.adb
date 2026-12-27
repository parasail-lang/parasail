------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2026, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE.                            --
--                                                                          --
-- As a special exception under Section 7 of GPL version 3, you are granted --
-- additional permissions described in the GCC Runtime Library Exception,   --
-- version 3.1, as published by the Free Software Foundation. See           --
-- documentation/COPYING3 and documentation/GCC_RUNTIME3_1 for details.     --
--                                                                          --
-- In particular,  you can freely  distribute your programs  built with     --
-- the ParaSail, Sparkel, Javallel, or Parython compiler, including any     --
-- required library run-time units written in Ada or in any of the above    --
-- languages, using any licensing terms  of your choosing.                  --
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

with Ada.Text_IO;
package body PSC.Rationals is

   package UI renames Univ_Integers;
   use Univ_Integers;
   use type Univ_Real;

   function Make (Num, Den : Univ_Integer) return Rational is
   begin
      if Den = UI.Zero then
         if Num = UI.Zero then
            raise Constraint_Error with "0/0 is not a number";
         end if;
         return
           (Num => (if Num < UI.Zero then UI.Minus_One else UI.One),
            Den => UI.Zero);
      elsif Den = UI.One then
         return (Num, Den);
      elsif Den < UI.Zero then
         return Make (-Num, -Den);
      else
         declare
            Divisor : constant Univ_Integer := GCD (Num, Den);
         begin
            return
              (if Divisor = UI.One then (Num, Den)
               else (Num / Divisor, Den / Divisor));
         end;
      end if;
   end Make;

   function "-" (Right : Rational) return Rational is
     ((-Right.Num, Right.Den));

   function "abs" (Right : Rational) return Rational is
     ((abs Right.Num, Right.Den));

   function "+" (Left, Right : Rational) return Rational is
     (if Left.Den = Right.Den
        and then (Left.Den /= UI.Zero or else Left.Num = Right.Num)
      then Make (Left.Num + Right.Num, Left.Den)
      else Make (Left.Num * Right.Den + Right.Num * Left.Den,
                 Left.Den * Right.Den));
   --  Infinity plus infinity is infinity

   function "-" (Left, Right : Rational) return Rational is
     (Left + (-Right));

   function "*" (Left, Right : Rational) return Rational is
     (Make (Left.Num * Right.Num, Left.Den * Right.Den));

   function "/" (Left, Right : Rational) return Rational is
     (Make (Left.Num * Right.Den, Left.Den * Right.Num));

   function "**" (Left : Rational; Right : Integer) return Rational is
     (if Right >= 0
      then (Left.Num ** Right, Left.Den ** Right)
      elsif Left.Num < UI.Zero
      then Make ((-Left.Den) ** (-Right), (-Left.Num) ** (-Right))
      else Make (Left.Den ** (-Right), Left.Num ** (-Right)));
   --  Powers of numbers without a common factor do not have one either

   function "<" (Left, Right : Rational) return Boolean is
     (if Left.Den = Right.Den then Left.Num < Right.Num
      else Left.Num * Right.Den < Right.Num * Left.Den);

   function "**" (Left : Rational; Right : Univ_Integer) return Rational is
      Limit : constant Univ_Integer :=
        From_Word (Interpreter.Word_Type (Integer'Last));
   begin
      if abs Right <= Limit then
         return Left ** Integer (From_Univ_Integer (Right));
      elsif abs Left.Num > UI.One or else Left.Den > UI.One then
         raise Storage_Error with "number has too many digits";
      else
         --  Left is 0, 1, -1 or infinite, so only the sign of Right and
         --  whether it is odd matter
         return Left **
           (Integer (From_Univ_Integer (Right rem UI.Two))
              + (if Right > UI.Zero then 2 else -2));
      end if;
   end "**";

   function To_Integer (Val : Rational; Rounding : Rounding_Kind := Nearest)
     return Univ_Integer is
      Quotient, Rest : Univ_Integer;
   begin
      if Is_Infinite (Val) then
         raise Constraint_Error with "infinite value";
      end if;
      Quotient := Val.Num / Val.Den;
      Rest := Val.Num rem Val.Den;
      case Rounding is
         when Toward_Zero =>
            return Quotient;
         when Down =>
            return
              (if Rest < UI.Zero then Quotient - UI.One else Quotient);
         when Nearest =>
            return
              (if UI.Two * abs Rest < Val.Den then Quotient
               elsif Rest < UI.Zero then Quotient - UI.One
               else Quotient + UI.One);
      end case;
   end To_Integer;

   function To_Rational (Val : Univ_Real) return Rational is
      Digs : constant := Univ_Real'Machine_Mantissa;
   begin
      if Val > Univ_Real'Last then
         return Infinity;
      elsif Val < Univ_Real'First then
         return -Infinity;
      elsif not (Val = Val) then
         raise Constraint_Error with "not a number";
      elsif Val = 0.0 then
         return Zero;
      end if;
      declare
         Mantissa : constant Univ_Integer := From_Word
           (Interpreter.Word_Type
              (Univ_Real'Scaling (Univ_Real'Fraction (Val), Digs)));
         Exponent : constant Integer := Univ_Real'Exponent (Val) - Digs;
      begin
         return
           (if Exponent >= 0
            then To_Rational (Mantissa * UI.Two ** Exponent)
            else Make (Mantissa, UI.Two ** (-Exponent)));
      end;
   end To_Rational;

   function Bit_Length (Val : Univ_Integer) return Natural is
   --  Return the number of bits of Val, which is positive
      Low  : Natural := 0;
      High : Positive := 64;
   begin
      while Val >= UI.Two ** High loop
         Low := High;
         High := 2 * High;
      end loop;
      --  2 ** Low <= Val < 2 ** High
      while High - Low > 1 loop
         declare
            Mid : constant Positive := (Low + High) / 2;
         begin
            if Val >= UI.Two ** Mid then
               Low := Mid;
            else
               High := Mid;
            end if;
         end;
      end loop;
      return High;
   end Bit_Length;

   function To_Real (Val : Rational) return Univ_Real is
      Digs : constant := Univ_Real'Machine_Mantissa;
      Exact_Limit : constant Univ_Integer := UI.Two ** Digs;
      Max_Shift : constant := Digs - Univ_Real'Machine_Emin;
      --  The least positive number is 2.0 ** (-Max_Shift)

      Num : constant Univ_Integer := abs Val.Num;
      Shift : Integer;
      Scaled : Rational;
      Quotient, Rest : Univ_Integer;
      Result : Univ_Real;
   begin
      if Is_Infinite (Val) then
         Result := Univ_Real'Last;
         Result := Result * 2.0;
      elsif Num <= Exact_Limit and then Val.Den <= Exact_Limit then
         --  Both are represented exactly, so the quotient is rounded once
         Result := Univ_Int_To_Float (Num) / Univ_Int_To_Float (Val.Den);
      else
         Shift := Integer'Min
           (Digs - Bit_Length (Num) + Bit_Length (Val.Den), Max_Shift);
         loop
            --  Scaled is Val * 2 ** Shift, but not in lowest terms
            Scaled :=
              (if Shift >= 0 then (Num * UI.Two ** Shift, Val.Den)
               else (Num, Val.Den * UI.Two ** (-Shift)));
            Quotient := Scaled.Num / Scaled.Den;
            --  This is done once or twice
            exit when Quotient < Exact_Limit;
            Shift := Shift - 1;
         end loop;
         Rest := UI.Two * (Scaled.Num rem Scaled.Den);
         if Rest > Scaled.Den
           or else (Rest = Scaled.Den
                    and then Quotient rem UI.Two = UI.One)
         then
            Quotient := Quotient + UI.One;
         end if;
         Result := Univ_Int_To_Float (Quotient);
         if Univ_Real'Exponent (Result) - Shift > Univ_Real'Machine_Emax then
            return To_Real (if Val.Num < UI.Zero then -Infinity else Infinity);
         end if;
         Result := Univ_Real'Scaling (Result, -Shift);
      end if;
      return (if Val.Num < UI.Zero then -Result else Result);
   end To_Real;

   function Simplest (Val : Univ_Real) return Rational is
      Exact : constant Rational := To_Rational (Val);
   begin
      if Is_Infinite (Exact) or else Val = 0.0
        or else abs Univ_Real'Fraction (Val) = 0.5
      then
         --  A power of two
         return Exact;
      end if;

      declare
         --  At most 12 digits
         package Real_IO is new Ada.Text_IO.Float_IO (Univ_Real);
         Str : String (1 .. 40);
         Result : Rational;
      begin
         Real_IO.Put (Str, Val, Aft => 11, Exp => 5);
         Result := Value (Str);
         if To_Real (Result) = Val then
            return Result;
         end if;
      end;

      declare
         --  Try the convergents of the continued fraction
         Rest : Rational := abs Exact;
         Whole : Univ_Integer;
         P0, Q1 : Univ_Integer := UI.Zero;
         P1, Q0 : Univ_Integer := UI.One;
         --  P1/Q1 is the latest convergent, and P0/Q0 the one before
         P2, Q2 : Univ_Integer;
      begin
         loop
            Whole := To_Integer (Rest, Toward_Zero);
            P2 := Whole * P1 + P0;
            Q2 := Whole * Q1 + Q0;
            Rest := Rest - To_Rational (Whole);
            exit when Rest = Zero
              or else To_Real ((P2, Q2)) = abs Val;
            Rest := One / Rest;
            P0 := P1;
            Q0 := Q1;
            P1 := P2;
            Q1 := Q2;
         end loop;
         return (if Val < 0.0 then (-P2, Q2) else (P2, Q2));
      end;
   end Simplest;

   function Image (Val : Rational; Fore, Aft, Exp : Natural) return String is
      Num_Decimals : constant Positive := Integer'Max (Aft, 1);
      Magnitude    : constant Rational := abs Val;

      function Power_Of_Ten (Exponent : Integer) return Rational is
        (To_Rational (UI.Ten) ** Exponent);

      function Padded (Str : String; Length : Natural; Pad : Character)
        return String is
        ((1 .. Length - Str'Length => Pad) & Str);

      function With_Point (Number : Univ_Integer) return String is
      --  Return the image of Number / 10 ** Num_Decimals, with a sign and
      --  leading blanks
         Digs : constant String :=
           Padded (Image (Number), Num_Decimals + 1, '0');
         Point : constant Natural := Digs'Last - Num_Decimals;
      begin
         return Padded
           ((if Val.Num < UI.Zero then "-" else "")
              & Digs (Digs'First .. Point), Fore, ' ')
           & '.' & Digs (Point + 1 .. Digs'Last);
      end With_Point;
   begin
      if Exp = 0 then
         return With_Point
           (To_Integer (Magnitude * Power_Of_Ten (Num_Decimals)));
      end if;

      declare
         Exponent : Integer := 0;
         Number   : Univ_Integer := UI.Zero;
      begin
         if Val.Num /= UI.Zero then
            Exponent :=
              Image (Magnitude.Num)'Length - Image (Magnitude.Den)'Length;
            if Magnitude < Power_Of_Ten (Exponent) then
               Exponent := Exponent - 1;
            end if;
            Number := To_Integer
              (Magnitude * Power_Of_Ten (Num_Decimals - Exponent));
            if Number = UI.Ten ** (Num_Decimals + 1) then
               --  Rounded up to a power of ten
               Number := UI.Ten ** Num_Decimals;
               Exponent := Exponent + 1;
            end if;
         end if;
         return With_Point (Number)
           & 'E' & (if Exponent < 0 then '-' else '+')
           & Padded
               (Image (From_Word (Interpreter.Word_Type (abs Exponent))),
                Exp - 1, '0');
      end;
   end Image;

   function Value (Str : String) return Rational is
      First : Positive := Str'First;
      Last  : Natural := Str'Last;
      Next  : Positive;
      Is_Negative : Boolean := False;

      Base     : Integer := 10;
      Exponent : Integer := 0;
      Scale    : Natural := 0;  --  Number of digits after the point
      Whole    : Univ_Integer;
      Result   : Rational;

      function Digit (C : Character) return Integer is
        (case C is
         when '0' .. '9' => Character'Pos (C) - Character'Pos ('0'),
         when 'a' .. 'f' => Character'Pos (C) - Character'Pos ('a') + 10,
         when 'A' .. 'F' => Character'Pos (C) - Character'Pos ('A') + 10,
         when others     => Integer'Last);

      procedure Get_Numeral
        (Radix : Integer; Result : in out Univ_Integer; Count : out Natural);
      --  Append the digits at Next to Result.  There must be at least one,
      --  and an underscore must be between two digits.

      procedure Get_Numeral
        (Radix : Integer; Result : in out Univ_Integer; Count : out Natural)
      is
      begin
         Count := 0;
         loop
            if Next > Last or else Digit (Str (Next)) >= Radix then
               raise Invalid_Literal;
            end if;
            Result := Result * From_Word (Interpreter.Word_Type (Radix))
              + From_Word (Interpreter.Word_Type (Digit (Str (Next))));
            Count := Count + 1;
            Next := Next + 1;
            if Next <= Last and then Str (Next) = '_' then
               Next := Next + 1;
            else
               exit when Next > Last or else Digit (Str (Next)) >= Radix;
            end if;
         end loop;
      end Get_Numeral;

      function Small (Val : Univ_Integer) return Integer is
        (if Val > From_Word (1_000_000) then raise Invalid_Literal
         else Integer (From_Univ_Integer (Val)));

      Count : Natural;
   begin
      while First <= Last and then Str (First) = ' ' loop
         First := First + 1;
      end loop;
      while Last >= First and then Str (Last) = ' ' loop
         Last := Last - 1;
      end loop;
      if First > Last then
         raise Invalid_Literal;
      elsif Str (First) in '+' | '-' then
         Is_Negative := Str (First) = '-';
         First := First + 1;
      end if;

      Next := First;
      Whole := UI.Zero;
      Get_Numeral (10, Whole, Count);
      if Next <= Last and then Str (Next) = '#' then
         Base := Small (Whole);
         if Base not in 2 .. 16 then
            raise Invalid_Literal;
         end if;
         Next := Next + 1;
         Whole := UI.Zero;
         Get_Numeral (Base, Whole, Count);
         if Next <= Last and then Str (Next) = '.' then
            Next := Next + 1;
            Get_Numeral (Base, Whole, Scale);
         end if;
         if Next > Last or else Str (Next) /= '#' then
            raise Invalid_Literal;
         end if;
         Next := Next + 1;
      elsif Next <= Last and then Str (Next) = '.' then
         Next := Next + 1;
         Get_Numeral (10, Whole, Scale);
      end if;

      if Next <= Last and then Str (Next) in 'e' | 'E' then
         Next := Next + 1;
         declare
            Is_Minus : constant Boolean :=
              Next <= Last and then Str (Next) = '-';
            Power : Univ_Integer := UI.Zero;
         begin
            if Is_Minus or else (Next <= Last and then Str (Next) = '+') then
               Next := Next + 1;
            end if;
            Get_Numeral (10, Power, Count);
            Exponent := (if Is_Minus then -Small (Power) else Small (Power));
         end;
      end if;
      if Next <= Last then
         raise Invalid_Literal;
      end if;

      Result := To_Rational (Whole);
      if Exponent /= Scale then
         Result := Result
           * To_Rational (From_Word (Interpreter.Word_Type (Base)))
             ** (Exponent - Scale);
      end if;
      return (if Is_Negative then -Result else Result);
   end Value;

end PSC.Rationals;
