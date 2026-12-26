--  Ada.Decimal (RM F.2)

package Ada.Decimal is
   pragma Pure;

   Max_Scale : constant := 18;
   Min_Scale : constant := -18;

   Min_Delta : constant := 10.0 ** (-18);
   Max_Delta : constant := 10.0 ** 18;

   Max_Decimal_Digits : constant := 18;

   generic
      type Dividend_Type  is delta <> digits <>;
      type Divisor_Type   is delta <> digits <>;
      type Quotient_Type  is delta <> digits <>;
      type Remainder_Type is delta <> digits <>;
   procedure Divide
     (Dividend  : in Dividend_Type;
      Divisor   : in Divisor_Type;
      Quotient  : out Quotient_Type;
      Remainder : out Remainder_Type);

end Ada.Decimal;
