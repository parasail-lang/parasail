------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2021, AdaCore                     --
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

with Ada.Numerics.Generic_Elementary_Functions;
with Ada.Unchecked_Conversion;

with PSC.Interpreter.Builtins;
with PSC.Strings;
pragma Elaborate (PSC.Interpreter.Builtins);
pragma Elaborate (PSC.Strings);

package body PSC.Interpreter.Host_Math is

   package Functions is new
     Ada.Numerics.Generic_Elementary_Functions (Long_Float);
   use Functions;

   function To_Real is new
     Ada.Unchecked_Conversion (Word_Type, Long_Float);
   function To_Word is new
     Ada.Unchecked_Conversion (Long_Float, Word_Type);

   --  The order must match
   --  lib/ada_rts/ada-numerics-generic_elementary_functions.adb

   type Function_Kind is
     (Op_Sqrt, Op_Log, Op_Exp, Op_Power,
      Op_Sin, Op_Cos, Op_Tan, Op_Cot,
      Op_Arcsin, Op_Arccos, Op_Arctan, Op_Arccot,
      Op_Sinh, Op_Cosh, Op_Tanh, Op_Coth,
      Op_Arcsinh, Op_Arccosh, Op_Arctanh, Op_Arccoth,
      Op_Sin_Cycle, Op_Cos_Cycle, Op_Tan_Cycle, Op_Cot_Cycle,
      --  The order of these must match A2X.Core.Floats in lib/aaa.a2i
      Op_Floor, Op_Ceiling, Op_Rounding, Op_Truncation,
      Op_Unbiased_Rounding, Op_Fraction, Op_Pred, Op_Succ,
      Op_Exponent, Op_Compose, Op_Scaling, Op_Leading_Part,
      Op_Copy_Sign, Op_Adjacent, Op_Remainder);

   procedure Real_Function
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Real_Function (Kind : Integer; X, Y : Float) return Float
   --  Return the value of the function, whose arguments have been checked.
   --  Y is not used by functions of one argument.  Raise Constraint_Error if
   --  the result is infinite.
   pragma Export (Ada, Real_Function, "_psc_host_real_function");

   procedure Real_Function
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      X : constant Long_Float := To_Real (Fetch_Word (Params, 2));
      Y : constant Long_Float := To_Real (Fetch_Word (Params, 3));
      Result : Long_Float;
   begin
      case Function_Kind'Val (Fetch_Word (Params, 1)) is
         when Op_Sqrt      => Result := Sqrt (X);
         when Op_Log       => Result := Log (X);
         when Op_Exp       => Result := Exp (X);
         when Op_Power     => Result := X ** Y;
         when Op_Sin       => Result := Sin (X);
         when Op_Cos       => Result := Cos (X);
         when Op_Tan       => Result := Tan (X);
         when Op_Cot       => Result := Cot (X);
         when Op_Arcsin    => Result := Arcsin (X);
         when Op_Arccos    => Result := Arccos (X);
         when Op_Arctan    => Result := Arctan (X, Y);
         when Op_Arccot    => Result := Arccot (X, Y);
         when Op_Sinh      => Result := Sinh (X);
         when Op_Cosh      => Result := Cosh (X);
         when Op_Tanh      => Result := Tanh (X);
         when Op_Coth      => Result := Coth (X);
         when Op_Arcsinh   => Result := Arcsinh (X);
         when Op_Arccosh   => Result := Arccosh (X);
         when Op_Arctanh   => Result := Arctanh (X);
         when Op_Arccoth   => Result := Arccoth (X);
         when Op_Sin_Cycle => Result := Sin (X, Y);
         when Op_Cos_Cycle => Result := Cos (X, Y);
         when Op_Tan_Cycle => Result := Tan (X, Y);
         when Op_Cot_Cycle => Result := Cot (X, Y);

         when Op_Floor      => Result := Long_Float'Floor (X);
         when Op_Ceiling    => Result := Long_Float'Ceiling (X);
         when Op_Rounding   => Result := Long_Float'Rounding (X);
         when Op_Truncation => Result := Long_Float'Truncation (X);
         when Op_Unbiased_Rounding =>
            Result := Long_Float'Unbiased_Rounding (X);
         when Op_Fraction  => Result := Long_Float'Fraction (X);
         when Op_Pred      => Result := Long_Float'Pred (X);
         when Op_Succ      => Result := Long_Float'Succ (X);
         when Op_Exponent  => Result := Long_Float (Long_Float'Exponent (X));
         when Op_Compose   =>
            Result := Long_Float'Compose (X, Integer (Y));
         when Op_Scaling   =>
            Result := Long_Float'Scaling (X, Integer (Y));
         when Op_Leading_Part =>
            Result := Long_Float'Leading_Part (X, Integer (Y));
         when Op_Copy_Sign => Result := Long_Float'Copy_Sign (X, Y);
         when Op_Adjacent  => Result := Long_Float'Adjacent (X, Y);
         when Op_Remainder => Result := Long_Float'Remainder (X, Y);
      end case;
      if not Result'Valid then
         raise Constraint_Error with "result is out of range";
      end if;
      Store_Word (Params, 0, To_Word (Result));
   end Real_Function;

   use PSC.Strings;
begin
   Builtins.Register_Builtin
     (String_Lookup ("#host_real_function"), Real_Function'Access);
end PSC.Interpreter.Host_Math;
