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

with Ada.Characters.Conversions;
with PSC.Interpreter.Builtins;
with PSC.Rationals;
with PSC.Strings;
with PSC.Univ_Integers;
with PSC.Univ_Strings;
pragma Elaborate (PSC.Interpreter.Builtins);
pragma Elaborate (PSC.Strings);

package body PSC.Interpreter.Rational_Builtins is

   use PSC.Rationals;
   use PSC.Univ_Integers;

   function Rational_Param (Params : Word_Ptr; Index : Offset_Within_Area)
     return Rational is
     (Make (Fetch_Univ_Integer (Params, Index),
            Fetch_Univ_Integer (Params, Index + 1)));

   procedure Return_Rational
     (Params : Word_Ptr; Index : Offset_Within_Area; Result : Rational);
   --  Store the numerator and the denominator in the objects to which the
   --  parameters at Index and Index + 1 refer

   procedure Return_Rational
     (Params : Word_Ptr; Index : Offset_Within_Area; Result : Rational) is
   begin
      Store_Univ_Integer (Fetch_Word_Ptr (Params, Index), 0, Num (Result));
      Store_Univ_Integer
        (Fetch_Word_Ptr (Params, Index + 1), 0, Den (Result));
   end Return_Rational;

   --  The order must match PSL::Core::Rational in lib/aaa.psi and
   --  lib/ada_rts/ada-numerics-big_numbers-big_reals.adb

   type Operation_Kind is (Op_Make, Op_Add, Op_Subtract, Op_Multiply,
                           Op_Divide, Op_Power);

   procedure Rational_Operation
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Rational_Operation
   --    (Op, Left_Num, Left_Den, Right_Num, Right_Den : Univ_Integer;
   --     var Num, Den : Univ_Integer)
   --  Op_Make reduces Left to lowest terms.  The exponent of Op_Power is
   --  Right_Num.
   pragma Export (Ada, Rational_Operation, "_psc_rational_operation");

   procedure Rational_Operation
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Left : constant Rational := Rational_Param (Params, 1);
      Result : Rational;
   begin
      case Operation_Kind'Val (Fetch_Word (Params, 0)) is
         when Op_Make     => Result := Left;
         when Op_Add      => Result := Left + Rational_Param (Params, 3);
         when Op_Subtract => Result := Left - Rational_Param (Params, 3);
         when Op_Multiply => Result := Left * Rational_Param (Params, 3);
         when Op_Divide   => Result := Left / Rational_Param (Params, 3);
         when Op_Power    =>
            Result := Left ** Fetch_Univ_Integer (Params, 3);
      end case;
      Return_Rational (Params, 5, Result);
   end Rational_Operation;

   procedure Rational_Compare
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Rational_Compare
   --    (Left_Num, Left_Den, Right_Num, Right_Den : Univ_Integer)
   --    -> Univ_Integer
   --  Return -1, 0 or 1
   pragma Export (Ada, Rational_Compare, "_psc_rational_compare");

   procedure Rational_Compare
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Left  : constant Rational := Rational_Param (Params, 1);
      Right : constant Rational := Rational_Param (Params, 3);
   begin
      Store_Word
        (Params, 0,
         (if Left = Right then 0 elsif Left < Right then -1 else 1));
   end Rational_Compare;

   procedure Rational_To_Integer
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Rational_To_Integer
   --    (Rounding, Num, Den : Univ_Integer) -> Univ_Integer
   --  Rounding is 0 for the nearest integer, 1 toward zero, 2 down
   pragma Export (Ada, Rational_To_Integer, "_psc_rational_to_integer");

   procedure Rational_To_Integer
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
   begin
      Store_Univ_Integer
        (Params, 0, To_Integer
           (Rational_Param (Params, 2),
            Rounding_Kind'Val (Fetch_Word (Params, 1))));
   end Rational_To_Integer;

   procedure Real_To_Rational
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Real_To_Rational
   --    (Real : Univ_Real; Is_Simplest : Univ_Integer;
   --     var Num, Den : Univ_Integer)
   --  Return the exact value, or if Is_Simplest is 1, the simple fraction
   --  that Real stands for
   pragma Export (Ada, Real_To_Rational, "_psc_real_to_rational");

   procedure Real_To_Rational
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Real : constant Univ_Real := Fetch_Real (Params, 0);
   begin
      Return_Rational
        (Params, 2,
         (if Fetch_Word (Params, 1) = 1 then Simplest (Real)
          else To_Rational (Real)));
   end Real_To_Rational;

   procedure Rational_To_Real
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Rational_To_Real (Num, Den : Univ_Integer) -> Univ_Real
   pragma Export (Ada, Rational_To_Real, "_psc_rational_to_real");

   procedure Rational_To_Real
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
   begin
      Store_Real (Params, 0, To_Real (Rational_Param (Params, 1)));
   end Rational_To_Real;

   procedure Rational_Value
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Rational_Value
   --    (Str : Univ_String; var Num, Den : optional Univ_Integer)
   --  Num and Den become null if Str is not a numeric literal
   pragma Export (Ada, Rational_Value, "_psc_rational_value");

   procedure Rational_Value
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Str : constant Wide_Wide_String :=
        Univ_Strings.To_Wide_Wide_String
          (Univ_Strings.From_Word_Type (Fetch_Word (Params, 0)));
   begin
      Return_Rational
        (Params, 1, Value (Ada.Characters.Conversions.To_String
           (Str, Substitute => '?')));
   exception
      when Invalid_Literal =>
         Store_Word (Fetch_Word_Ptr (Params, 1), 0, Null_Value);
         Store_Word (Fetch_Word_Ptr (Params, 2), 0, Null_Value);
   end Rational_Value;

   procedure Rational_Image
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr);
   --  func Rational_Image (Num, Den, Fore, Aft, Exp : Univ_Integer)
   --    -> Univ_String
   pragma Export (Ada, Rational_Image, "_psc_rational_image");

   procedure Rational_Image
     (Context     : in out Exec_Context;
      Params      : Word_Ptr;
      Static_Link : Non_Op_Map_Type_Ptr)
   is
      Str : constant String := Image
        (Rational_Param (Params, 1),
         Fore => Natural (Fetch_Word (Params, 3)),
         Aft  => Natural (Fetch_Word (Params, 4)),
         Exp  => Natural (Fetch_Word (Params, 5)));
   begin
      Store_Word (Params, 0, Univ_Strings.To_Word_Type
        (Univ_Strings.From_Wide_Wide_String
           (Ada.Characters.Conversions.To_Wide_Wide_String (Str),
            Null_For_Rgn => Fetch_Word (Params, 0))));
   end Rational_Image;

   use PSC.Interpreter.Builtins;
   use PSC.Strings;
begin
   Register_Builtin
     (String_Lookup ("#rational_operation"), Rational_Operation'Access);
   Register_Builtin
     (String_Lookup ("#rational_compare"), Rational_Compare'Access);
   Register_Builtin
     (String_Lookup ("#rational_to_integer"), Rational_To_Integer'Access);
   Register_Builtin
     (String_Lookup ("#real_to_rational"), Real_To_Rational'Access);
   Register_Builtin
     (String_Lookup ("#rational_to_real"), Rational_To_Real'Access);
   Register_Builtin
     (String_Lookup ("#rational_value"), Rational_Value'Access);
   Register_Builtin
     (String_Lookup ("#rational_image"), Rational_Image'Access);
end PSC.Interpreter.Rational_Builtins;
