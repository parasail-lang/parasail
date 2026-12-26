with Ada.Numerics.Generic_Elementary_Functions;

package body Ada.Numerics.Generic_Complex_Elementary_Functions is

   package Functions is new Ada.Numerics.Generic_Elementary_Functions
     (Real'Base);

   Zero : constant Complex := (0.0, 0.0);
   One  : constant Complex := (1.0, 0.0);

   function Times_I (X : Complex) return Complex is ((-X.Im, X.Re));

   function Sqrt (X : Complex) return Complex is
      Size, Re, Im : Real'Base;
   begin
      if X = Zero then
         return X;
      elsif X.Im = 0.0 then
         if X.Re > 0.0 then
            return (Functions.Sqrt (X.Re), 0.0);
         else
            return (0.0, Functions.Sqrt (-X.Re));
         end if;
      end if;
      Size := Modulus (X);
      if X.Re >= 0.0 then
         Re := Functions.Sqrt (0.5 * (Size + X.Re));
         Im := X.Im / (2.0 * Re);
      else
         Im := Functions.Sqrt (0.5 * (Size - X.Re));
         if X.Im < 0.0 then
            Im := -Im;
         end if;
         Re := X.Im / (2.0 * Im);
      end if;
      return (Re, Im);
   end Sqrt;

   function Log (X : Complex) return Complex is
   begin
      if X = Zero then
         raise Constraint_Error;
      end if;
      return (Functions.Log (Modulus (X)), Argument (X));
   end Log;

   function Exp (X : Complex) return Complex is
      Size : constant Real'Base := Functions.Exp (X.Re);
   begin
      return (Size * Functions.Cos (X.Im), Size * Functions.Sin (X.Im));
   end Exp;

   function Exp (X : Imaginary) return Complex is
     ((Functions.Cos (Im (X)), Functions.Sin (Im (X))));

   function "**" (Left : Complex; Right : Complex) return Complex is
   begin
      if Right = Zero and then Left = Zero then
         raise Argument_Error;
      elsif Left = Zero then
         if Right.Re < 0.0 then
            raise Constraint_Error;
         end if;
         return Zero;
      elsif Right = Zero then
         return One;
      elsif Right = One then
         return Left;
      end if;
      return Exp (Right * Log (Left));
   end "**";

   function "**" (Left : Complex; Right : Real'Base) return Complex is
     (Left ** Complex'(Right, 0.0));

   function "**" (Left : Real'Base; Right : Complex) return Complex is
     (Complex'(Left, 0.0) ** Right);

   function Sin (X : Complex) return Complex is
     ((Functions.Sin (X.Re) * Functions.Cosh (X.Im),
       Functions.Cos (X.Re) * Functions.Sinh (X.Im)));

   function Cos (X : Complex) return Complex is
     ((Functions.Cos (X.Re) * Functions.Cosh (X.Im),
       -(Functions.Sin (X.Re) * Functions.Sinh (X.Im))));

   function Tan (X : Complex) return Complex is
     (if X = Zero then X else Sin (X) / Cos (X));

   function Cot (X : Complex) return Complex is
   begin
      if X = Zero then
         raise Constraint_Error;
      end if;
      return Cos (X) / Sin (X);
   end Cot;

   function Arcsin (X : Complex) return Complex is
      Temp : Complex;
   begin
      if X = Zero then
         return X;
      end if;
      --  -i * Log (i*X + Sqrt (1 - X*X))
      Temp := Log (Times_I (X) + Sqrt (One - X * X));
      return (Temp.Im, -Temp.Re);
   end Arcsin;

   function Arccos (X : Complex) return Complex is
      Temp : Complex;
   begin
      if X = One then
         return Zero;
      end if;
      Temp := Arcsin (X);
      return (Ada.Numerics.Pi / 2.0 - Temp.Re, -Temp.Im);
   end Arccos;

   function Arctan (X : Complex) return Complex is
      Temp : Complex;
   begin
      if X = Zero then
         return X;
      end if;
      --  i/2 * (Log (1 - i*X) - Log (1 + i*X))
      Temp := Log (One - Times_I (X)) - Log (One + Times_I (X));
      return (-0.5 * Temp.Im, 0.5 * Temp.Re);
   end Arctan;

   function Arccot (X : Complex) return Complex is
      Temp : Complex;
   begin
      Temp := Arctan (X);
      return (Ada.Numerics.Pi / 2.0 - Temp.Re, -Temp.Im);
   end Arccot;

   function Sinh (X : Complex) return Complex is
     ((Functions.Sinh (X.Re) * Functions.Cos (X.Im),
       Functions.Cosh (X.Re) * Functions.Sin (X.Im)));

   function Cosh (X : Complex) return Complex is
     ((Functions.Cosh (X.Re) * Functions.Cos (X.Im),
       Functions.Sinh (X.Re) * Functions.Sin (X.Im)));

   function Tanh (X : Complex) return Complex is
     (if X = Zero then X else Sinh (X) / Cosh (X));

   function Coth (X : Complex) return Complex is
   begin
      if X = Zero then
         raise Constraint_Error;
      end if;
      return Cosh (X) / Sinh (X);
   end Coth;

   function Arcsinh (X : Complex) return Complex is
     (if X = Zero then X else Log (X + Sqrt (One + X * X)));

   function Arccosh (X : Complex) return Complex is
     (if X = One then Zero
      else Log (X + Sqrt (X + One) * Sqrt (X - One)));

   function Arctanh (X : Complex) return Complex is
     (if X = Zero then X else 0.5 * (Log (One + X) - Log (One - X)));

   function Arccoth (X : Complex) return Complex is
   begin
      if X = Zero then
         return (0.0, Ada.Numerics.Pi / 2.0);
      end if;
      return 0.5 * (Log (X + One) - Log (X - One));
   end Arccoth;

end Ada.Numerics.Generic_Complex_Elementary_Functions;
