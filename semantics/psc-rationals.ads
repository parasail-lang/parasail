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

with PSC.Interpreter;
with PSC.Univ_Integers;
package PSC.Rationals is
   --  Exact arithmetic on fractions, built on Univ_Integer.  This is the
   --  only implementation, for the parser and the semantic phase, for
   --  PSL::Core::Rational, and for Ada.Numerics.Big_Numbers.Big_Reals.
   --
   --  A Rational is always in lowest terms, and its denominator is not
   --  negative.  A denominator of zero stands for plus or minus infinity,
   --  with a numerator of 1 or -1.  So dividing by zero is no error here;
   --  a user of this package that does not want infinities has to check for
   --  it first.  What is not a number, such as 0/0 or infinity minus
   --  infinity, raises Constraint_Error.

   use type Univ_Integers.Univ_Integer;
   subtype Univ_Integer is Univ_Integers.Univ_Integer;

   type Rational is private;
   --  The initial value of an object is zero

   function Make (Num, Den : Univ_Integer) return Rational;
   --  Return Num/Den in lowest terms

   function To_Rational (Int : Univ_Integer) return Rational;

   function Num (Val : Rational) return Univ_Integer;
   function Den (Val : Rational) return Univ_Integer;

   function Is_Infinite (Val : Rational) return Boolean;

   function Zero return Rational;
   function One return Rational;
   function Infinity return Rational;

   function "+" (Right : Rational) return Rational;
   function "-" (Right : Rational) return Rational;
   function "abs" (Right : Rational) return Rational;

   function "+" (Left, Right : Rational) return Rational;
   function "-" (Left, Right : Rational) return Rational;
   function "*" (Left, Right : Rational) return Rational;
   function "/" (Left, Right : Rational) return Rational;
   function "**" (Left : Rational; Right : Integer) return Rational;
   --  A negative exponent gives the reciprocal
   function "**" (Left : Rational; Right : Univ_Integer) return Rational;
   --  The same for any exponent; raise Storage_Error if the result is too
   --  large

   --  "=" is that of the representation, as that is unique

   function "<" (Left, Right : Rational) return Boolean;
   function "<=" (Left, Right : Rational) return Boolean;
   function ">" (Left, Right : Rational) return Boolean;
   function ">=" (Left, Right : Rational) return Boolean;

   type Rounding_Kind is (Nearest, Toward_Zero, Down);
   --  Nearest is away from zero if there are two

   function To_Integer (Val : Rational; Rounding : Rounding_Kind := Nearest)
     return Univ_Integer;
   --  Raise Constraint_Error if Val is infinite

   subtype Univ_Real is Interpreter.Univ_Real;

   function To_Rational (Val : Univ_Real) return Rational;
   --  Return the exact value, which may be infinite

   function To_Real (Val : Rational) return Univ_Real;
   --  Return the nearest floating point number; if there are two, that with
   --  an even mantissa.  The result is infinite if Val is too large.

   function Simplest (Val : Univ_Real) return Rational;
   --  Return the simple fraction, such as 1/60 or 1/1000, that Val stands
   --  for: a rational whose nearest floating point number is Val.  Used for
   --  the 'Small of a fixed point type.

   function Image (Val : Rational; Fore, Aft, Exp : Natural) return String;
   --  Return the same as Ada.Text_IO.Float_IO.Put, but exact.  Val must not
   --  be infinite.

   Invalid_Literal : exception;

   function Value (Str : String) return Rational;
   --  Return the exact value of a numeric literal in the syntax of Ada:
   --  "12", "1_000.25", "1.0E-10", "16#F.8#e+2", with an optional sign and
   --  leading and trailing spaces.  Raise Invalid_Literal if Str is not
   --  one.

private

   type Rational is record
      Num : Univ_Integer := Univ_Integers.Zero;
      Den : Univ_Integer := Univ_Integers.One;
   end record;

   function Num (Val : Rational) return Univ_Integer is (Val.Num);
   function Den (Val : Rational) return Univ_Integer is (Val.Den);

   function Is_Infinite (Val : Rational) return Boolean is
     (Val.Den = Univ_Integers.Zero);

   function To_Rational (Int : Univ_Integer) return Rational is
     ((Num => Int, Den => Univ_Integers.One));

   function Zero return Rational is (To_Rational (Univ_Integers.Zero));
   function One return Rational is (To_Rational (Univ_Integers.One));
   function Infinity return Rational is
     ((Num => Univ_Integers.One, Den => Univ_Integers.Zero));

   function "+" (Right : Rational) return Rational is (Right);

   function "<=" (Left, Right : Rational) return Boolean is
     (not (Right < Left));
   function ">" (Left, Right : Rational) return Boolean is (Right < Left);
   function ">=" (Left, Right : Rational) return Boolean is
     (not (Left < Right));

end PSC.Rationals;
