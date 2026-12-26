package body Ada.Numerics.Generic_Elementary_Functions is

   Two_Pi : constant := 2.0 * Pi;

   --  These must match interpreter/psc-interpreter-host_math.adb

   Op_Sqrt      : constant := 0;
   Op_Log       : constant := 1;
   Op_Exp       : constant := 2;
   Op_Power     : constant := 3;
   Op_Sin       : constant := 4;
   Op_Cos       : constant := 5;
   Op_Tan       : constant := 6;
   Op_Cot       : constant := 7;
   Op_Arcsin    : constant := 8;
   Op_Arccos    : constant := 9;
   Op_Arctan    : constant := 10;
   Op_Arccot    : constant := 11;
   Op_Sinh      : constant := 12;
   Op_Cosh      : constant := 13;
   Op_Tanh      : constant := 14;
   Op_Coth      : constant := 15;
   Op_Arcsinh   : constant := 16;
   Op_Arccosh   : constant := 17;
   Op_Arctanh   : constant := 18;
   Op_Arccoth   : constant := 19;
   Op_Sin_Cycle : constant := 20;
   Op_Cos_Cycle : constant := 21;
   Op_Tan_Cycle : constant := 22;
   Op_Cot_Cycle : constant := 23;

   function Real_Function (Kind : Integer; X, Y : Float) return Float
     with Import, External_Name => "#host_real_function";

   function Call (Kind : Integer; X, Y : Float_Type'Base)
   return Float_Type'Base is
     (Float_Type'Base (Real_Function (Kind, Float (X), Float (Y))));

   function Sqrt (X : Float_Type'Base) return Float_Type'Base is
   begin
      if X < 0.0 then
         raise Argument_Error;
      end if;
      return Call (Op_Sqrt, X, 0.0);
   end Sqrt;

   function Log (X : Float_Type'Base) return Float_Type'Base is
   begin
      if X < 0.0 then
         raise Argument_Error;
      end if;
      if X = 0.0 then
         raise Constraint_Error;
      end if;
      return Call (Op_Log, X, 0.0);
   end Log;

   function Log (X, Base : Float_Type'Base) return Float_Type'Base is
   begin
      if X < 0.0 or else Base <= 0.0 or else Base = 1.0 then
         raise Argument_Error;
      end if;
      if X = 0.0 then
         raise Constraint_Error;
      end if;
      return Log (X) / Log (Base);
   end Log;

   function Exp (X : Float_Type'Base) return Float_Type'Base is
   begin
      return Call (Op_Exp, X, 0.0);
   end Exp;

   function "**" (Left, Right : Float_Type'Base) return Float_Type'Base is
   begin
      if Left < 0.0 or else (Left = 0.0 and then Right = 0.0) then
         raise Argument_Error;
      end if;
      if Left = 0.0 and then Right < 0.0 then
         raise Constraint_Error;
      end if;
      return Call (Op_Power, Left, Right);
   end "**";

   function Sin (X : Float_Type'Base) return Float_Type'Base is
   begin
      return Call (Op_Sin, X, 0.0);
   end Sin;

   function Sin (X, Cycle : Float_Type'Base) return Float_Type'Base is
   begin
      if Cycle <= 0.0 then
         raise Argument_Error;
      end if;
      return Call (Op_Sin_Cycle, X, Cycle);
   end Sin;

   function Cos (X : Float_Type'Base) return Float_Type'Base is
   begin
      return Call (Op_Cos, X, 0.0);
   end Cos;

   function Cos (X, Cycle : Float_Type'Base) return Float_Type'Base is
   begin
      if Cycle <= 0.0 then
         raise Argument_Error;
      end if;
      return Call (Op_Cos_Cycle, X, Cycle);
   end Cos;

   function Tan (X : Float_Type'Base) return Float_Type'Base is
   begin
      return Call (Op_Tan, X, 0.0);
   end Tan;

   function Tan (X, Cycle : Float_Type'Base) return Float_Type'Base is
   begin
      if Cycle <= 0.0 then
         raise Argument_Error;
      end if;
      return Call (Op_Tan_Cycle, X, Cycle);
   end Tan;

   function Cot (X : Float_Type'Base) return Float_Type'Base is
   begin
      if X = 0.0 then
         raise Constraint_Error;
      end if;
      return Call (Op_Cot, X, 0.0);
   end Cot;

   function Cot (X, Cycle : Float_Type'Base) return Float_Type'Base is
   begin
      if Cycle <= 0.0 then
         raise Argument_Error;
      end if;
      if X = 0.0 then
         raise Constraint_Error;
      end if;
      return Call (Op_Cot_Cycle, X, Cycle);
   end Cot;

   function Arcsin (X : Float_Type'Base) return Float_Type'Base is
   begin
      if abs X > 1.0 then
         raise Argument_Error;
      end if;
      return Call (Op_Arcsin, X, 0.0);
   end Arcsin;

   function Arcsin (X, Cycle : Float_Type'Base) return Float_Type'Base is
   begin
      if Cycle <= 0.0 then
         raise Argument_Error;
      end if;
      if abs X > 1.0 then
         raise Argument_Error;
      end if;
      return Arcsin (X) * Cycle / Two_Pi;
   end Arcsin;

   function Arccos (X : Float_Type'Base) return Float_Type'Base is
   begin
      if abs X > 1.0 then
         raise Argument_Error;
      end if;
      return Call (Op_Arccos, X, 0.0);
   end Arccos;

   function Arccos (X, Cycle : Float_Type'Base) return Float_Type'Base is
   begin
      if Cycle <= 0.0 then
         raise Argument_Error;
      end if;
      if abs X > 1.0 then
         raise Argument_Error;
      end if;
      return Arccos (X) * Cycle / Two_Pi;
   end Arccos;

   function Arctan (Y : Float_Type'Base; X : Float_Type'Base := 1.0)
     return Float_Type'Base is
   begin
      if X = 0.0 and then Y = 0.0 then
         raise Argument_Error;
      end if;
      return Call (Op_Arctan, Y, X);
   end Arctan;

   function Arctan
     (Y : Float_Type'Base;
      X : Float_Type'Base := 1.0;
      Cycle : Float_Type'Base)
     return Float_Type'Base is
   begin
      if Cycle <= 0.0 then
         raise Argument_Error;
      end if;
      return Arctan (Y, X) * Cycle / Two_Pi;
   end Arctan;

   function Arccot (X : Float_Type'Base; Y : Float_Type'Base := 1.0)
     return Float_Type'Base is
   begin
      if X = 0.0 and then Y = 0.0 then
         raise Argument_Error;
      end if;
      return Call (Op_Arccot, X, Y);
   end Arccot;

   function Arccot
     (X : Float_Type'Base;
      Y : Float_Type'Base := 1.0;
      Cycle : Float_Type'Base)
     return Float_Type'Base is
   begin
      if Cycle <= 0.0 then
         raise Argument_Error;
      end if;
      return Arccot (X, Y) * Cycle / Two_Pi;
   end Arccot;

   function Sinh (X : Float_Type'Base) return Float_Type'Base is
   begin
      return Call (Op_Sinh, X, 0.0);
   end Sinh;

   function Cosh (X : Float_Type'Base) return Float_Type'Base is
   begin
      return Call (Op_Cosh, X, 0.0);
   end Cosh;

   function Tanh (X : Float_Type'Base) return Float_Type'Base is
   begin
      return Call (Op_Tanh, X, 0.0);
   end Tanh;

   function Coth (X : Float_Type'Base) return Float_Type'Base is
   begin
      if X = 0.0 then
         raise Constraint_Error;
      end if;
      return Call (Op_Coth, X, 0.0);
   end Coth;

   function Arcsinh (X : Float_Type'Base) return Float_Type'Base is
   begin
      return Call (Op_Arcsinh, X, 0.0);
   end Arcsinh;

   function Arccosh (X : Float_Type'Base) return Float_Type'Base is
   begin
      if X < 1.0 then
         raise Argument_Error;
      end if;
      return Call (Op_Arccosh, X, 0.0);
   end Arccosh;

   function Arctanh (X : Float_Type'Base) return Float_Type'Base is
   begin
      if abs X > 1.0 then
         raise Argument_Error;
      end if;
      if abs X = 1.0 then
         raise Constraint_Error;
      end if;
      return Call (Op_Arctanh, X, 0.0);
   end Arctanh;

   function Arccoth (X : Float_Type'Base) return Float_Type'Base is
   begin
      if abs X < 1.0 then
         raise Argument_Error;
      end if;
      if abs X = 1.0 then
         raise Constraint_Error;
      end if;
      return Call (Op_Arccoth, X, 0.0);
   end Arccoth;

end Ada.Numerics.Generic_Elementary_Functions;
