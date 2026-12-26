with Ada.Numerics.Generic_Elementary_Functions;

package body Ada.Numerics.Generic_Complex_Types is

   package Functions is new Ada.Numerics.Generic_Elementary_Functions (Real);

   function Re (X : Complex) return Real'Base is (X.Re);
   function Im (X : Complex) return Real'Base is (X.Im);
   function Im (X : Imaginary) return Real'Base is (X.Value);

   procedure Set_Re (X : in out Complex; Re : in Real'Base) is
   begin
      X.Re := Re;
   end Set_Re;

   procedure Set_Im (X : in out Complex; Im : in Real'Base) is
   begin
      X.Im := Im;
   end Set_Im;

   procedure Set_Im (X : out Imaginary; Im : in Real'Base) is
   begin
      X := (Value => Im);
   end Set_Im;

   function Compose_From_Cartesian (Re, Im : Real'Base) return Complex is
     ((Re, Im));
   function Compose_From_Cartesian (Re : Real'Base) return Complex is
     ((Re, 0.0));
   function Compose_From_Cartesian (Im : Imaginary) return Complex is
     ((0.0, Im.Value));

   function Modulus (X : Complex) return Real'Base is
      Large : Real'Base := abs X.Re;
      Small : Real'Base := abs X.Im;
      Temp  : Real'Base;
   begin
      if Small > Large then
         Temp := Large;
         Large := Small;
         Small := Temp;
      end if;
      --  Do it this way to avoid an overflow
      if Small = 0.0 then
         return Large;
      else
         return Large * Functions.Sqrt (1.0 + (Small / Large) ** 2);
      end if;
   end Modulus;

   function Argument (X : Complex) return Real'Base is
   begin
      if X.Re = 0.0 and then X.Im = 0.0 then
         return 0.0;
      end if;
      return Functions.Arctan (Y => X.Im, X => X.Re);
   end Argument;

   function Argument (X : Complex; Cycle : Real'Base) return Real'Base is
   begin
      if Cycle <= 0.0 then
         raise Argument_Error;
      elsif X.Re = 0.0 and then X.Im = 0.0 then
         return 0.0;
      end if;
      return Functions.Arctan (Y => X.Im, X => X.Re, Cycle => Cycle);
   end Argument;

   function Compose_From_Polar
     (Modulus, Argument : Real'Base) return Complex is
   begin
      if Modulus = 0.0 then
         return (0.0, 0.0);
      end if;
      return (Modulus * Functions.Cos (Argument),
              Modulus * Functions.Sin (Argument));
   end Compose_From_Polar;

   function Compose_From_Polar
     (Modulus, Argument, Cycle : Real'Base) return Complex is
   begin
      if Cycle <= 0.0 then
         raise Argument_Error;
      elsif Modulus = 0.0 then
         return (0.0, 0.0);
      end if;
      return (Modulus * Functions.Cos (Argument, Cycle),
              Modulus * Functions.Sin (Argument, Cycle));
   end Compose_From_Polar;

   function "+"
     (Right : Complex) return Complex is
     (Right);

   function "-"
     (Right : Complex) return Complex is
     ((-Right.Re, -Right.Im));

   function Conjugate
     (X : Complex) return Complex is
     ((X.Re, -X.Im));

   function "+"
     (Left, Right : Complex) return Complex is
     ((Left.Re + Right.Re, Left.Im + Right.Im));

   function "-"
     (Left, Right : Complex) return Complex is
     ((Left.Re - Right.Re, Left.Im - Right.Im));

   function "*"
     (Left, Right : Complex) return Complex
   is
   begin
      return (Left.Re * Right.Re - Left.Im * Right.Im,
              Left.Re * Right.Im + Left.Im * Right.Re);
   end "*";

   function "/"
     (Left, Right : Complex) return Complex
   is
      Ratio, Divisor : Real'Base;
   begin
      --  Smith's method avoids overflows
      if abs Right.Re >= abs Right.Im then
         if Right.Re = 0.0 then
            raise Constraint_Error with "division by zero";
         end if;
         Ratio := Right.Im / Right.Re;
         Divisor := Right.Re + Ratio * Right.Im;
         return ((Left.Re + Left.Im * Ratio) / Divisor,
                 (Left.Im - Left.Re * Ratio) / Divisor);
      else
         Ratio := Right.Re / Right.Im;
         Divisor := Right.Re * Ratio + Right.Im;
         return ((Left.Re * Ratio + Left.Im) / Divisor,
                 (Left.Im * Ratio - Left.Re) / Divisor);
      end if;
   end "/";

   function "**"
     (Left : Complex; Right : Integer) return Complex
   is
      Result : Complex := (1.0, 0.0);
      Factor : Complex := Left;
      Power  : Integer := abs Right;
   begin
      if Right < 0 and then Left.Re = 0.0 and then Left.Im = 0.0 then
         raise Constraint_Error with "division by zero";
      end if;
      while Power > 0 loop
         if Power mod 2 = 1 then
            Result := Result * Factor;
         end if;
         Power := Power / 2;
         if Power > 0 then
            Factor := Factor * Factor;
         end if;
      end loop;
      return (if Right >= 0 then Result else 1.0 / Result);
   end "**";

   function "+"
     (Right : Imaginary) return Imaginary is
     (Right);

   function "-"
     (Right : Imaginary) return Imaginary is
     ((Value => -Right.Value));

   function Conjugate
     (X : Imaginary) return Imaginary is
     ((Value => -X.Value));

   function "abs"
     (Right : Imaginary) return Real'Base is
     (abs Right.Value);

   function "+"
     (Left, Right : Imaginary) return Imaginary is
     ((Value => Left.Value + Right.Value));

   function "-"
     (Left, Right : Imaginary) return Imaginary is
     ((Value => Left.Value - Right.Value));

   function "*"
     (Left, Right : Imaginary) return Real'Base is
     (-(Left.Value * Right.Value));

   function "/"
     (Left, Right : Imaginary) return Real'Base is
     (Left.Value / Right.Value);

   function "**"
     (Left : Imaginary; Right : Integer) return Complex
   is
      Size : constant Real'Base := Left.Value ** Right;
   begin
      case Right mod 4 is
         when 0      => return (Size, 0.0);
         when 1      => return (0.0, Size);
         when 2      => return (-Size, 0.0);
         when others => return (0.0, -Size);
      end case;
   end "**";

   function "<"
     (Left, Right : Imaginary) return Boolean is
     (Left.Value < Right.Value);

   function "<="
     (Left, Right : Imaginary) return Boolean is
     (Left.Value <= Right.Value);

   function ">"
     (Left, Right : Imaginary) return Boolean is
     (Left.Value > Right.Value);

   function ">="
     (Left, Right : Imaginary) return Boolean is
     (Left.Value >= Right.Value);

   function "+"
     (Left : Complex; Right : Real'Base) return Complex is
     ((Left.Re + Right, Left.Im));

   function "+"
     (Left : Real'Base; Right : Complex) return Complex is
     ((Left + Right.Re, Right.Im));

   function "-"
     (Left : Complex; Right : Real'Base) return Complex is
     ((Left.Re - Right, Left.Im));

   function "-"
     (Left : Real'Base; Right : Complex) return Complex is
     ((Left - Right.Re, -Right.Im));

   function "*"
     (Left : Complex; Right : Real'Base) return Complex is
     ((Left.Re * Right, Left.Im * Right));

   function "*"
     (Left : Real'Base; Right : Complex) return Complex is
     ((Left * Right.Re, Left * Right.Im));

   function "/"
     (Left : Complex; Right : Real'Base) return Complex is
     ((Left.Re / Right, Left.Im / Right));

   function "/"
     (Left : Real'Base; Right : Complex) return Complex is
     (Complex'(Left, 0.0) / Right);

   function "+"
     (Left : Complex; Right : Imaginary) return Complex is
     ((Left.Re, Left.Im + Right.Value));

   function "+"
     (Left : Imaginary; Right : Complex) return Complex is
     ((Right.Re, Left.Value + Right.Im));

   function "-"
     (Left : Complex; Right : Imaginary) return Complex is
     ((Left.Re, Left.Im - Right.Value));

   function "-"
     (Left : Imaginary; Right : Complex) return Complex is
     ((-Right.Re, Left.Value - Right.Im));

   function "*"
     (Left : Complex; Right : Imaginary) return Complex is
     ((-(Left.Im * Right.Value), Left.Re * Right.Value));

   function "*"
     (Left : Imaginary; Right : Complex) return Complex is
     ((-(Left.Value * Right.Im), Left.Value * Right.Re));

   function "/"
     (Left : Complex; Right : Imaginary) return Complex is
     ((Left.Im / Right.Value, -(Left.Re / Right.Value)));

   function "/"
     (Left : Imaginary; Right : Complex) return Complex is
     (Complex'(0.0, Left.Value) / Right);

   function "+"
     (Left : Imaginary; Right : Real'Base) return Complex is
     ((Right, Left.Value));

   function "+"
     (Left : Real'Base; Right : Imaginary) return Complex is
     ((Left, Right.Value));

   function "-"
     (Left : Imaginary; Right : Real'Base) return Complex is
     ((-Right, Left.Value));

   function "-"
     (Left : Real'Base; Right : Imaginary) return Complex is
     ((Left, -Right.Value));

   function "*"
     (Left : Imaginary; Right : Real'Base) return Imaginary is
     ((Value => Left.Value * Right));

   function "*"
     (Left : Real'Base; Right : Imaginary) return Imaginary is
     ((Value => Left * Right.Value));

   function "/"
     (Left : Imaginary; Right : Real'Base) return Imaginary is
     ((Value => Left.Value / Right));

   function "/"
     (Left : Real'Base; Right : Imaginary) return Imaginary is
     ((Value => -(Left / Right.Value)));

end Ada.Numerics.Generic_Complex_Types;
