package body Ada.Decimal is

   procedure Divide
     (Dividend  : in Dividend_Type;
      Divisor   : in Divisor_Type;
      Quotient  : out Quotient_Type;
      Remainder : out Remainder_Type)
   is
      Result : constant Quotient_Type := Quotient_Type (Dividend / Divisor);
   begin
      Quotient := Result;
      Remainder := Remainder_Type
        (Float (Dividend) - Float (Divisor) * Float (Result));
   end Divide;

end Ada.Decimal;
