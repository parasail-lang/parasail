--  Ada.Numerics.Big_Numbers.Big_Reals (RM A.5.7)

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Numerics.Big_Numbers.Big_Integers;
use  Ada.Numerics.Big_Numbers.Big_Integers;
with Ada.Numerics.Big_Numbers.Big_Reals;
use  Ada.Numerics.Big_Numbers.Big_Reals;
procedure Reals is

   procedure Show (Name : String; X : Big_Real) is
   begin
      Put_Line (Name & " = " & To_Quotient_String (X));
   end Show;

   function Pi (Digs : Positive) return Big_Real is
   --  By Machin's formula
      Limit : constant Big_Real := 10.0 ** (-Digs - 2);

      function Arctan_Inverse (N : Big_Real) return Big_Real is
         Term : Big_Real := 1.0 / N;
         Sum  : Big_Real := 0.0;
         K    : Positive := 1;
      begin
         while abs Term > Limit loop
            Sum := Sum + Term / To_Real (K);
            Term := -Term / (N * N);
            K := K + 2;
         end loop;
         return Sum;
      end Arctan_Inverse;
   begin
      return 16.0 * Arctan_Inverse (5.0) - 4.0 * Arctan_Inverse (239.0);
   end Pi;

   procedure Read (Str : String) is
   begin
      Show ('"' & Str & '"', From_String (Str));
   exception
      when Constraint_Error => Put_Line ('"' & Str & '"' & " is no good");
   end Read;

   package Floats is new Float_Conversions (Long_Float);
   type Money is delta 0.01 range -1000.0 .. 1000.0 with Small => 0.01;
   package Moneys is new Fixed_Conversions (Money);
   type Hours is delta 1.0 / 60.0 range 0.0 .. 24.0 with Small => 1.0 / 60.0;
   package Times is new Fixed_Conversions (Hours);

   X : Big_Real := 0.1;
   None : Big_Real;
begin
   Show ("0.1 + 0.2", X + 0.2);
   Put_Line (Boolean'Image (X + 0.2 = 0.3));
   Show ("2/3 - 3/4", To_Big_Integer (2) / 3 - 0.75);
   Show ("2/-6", To_Big_Integer (2) / (-6));
   Show ("(-2/3) ** -3", (-2.0 / X / 30.0) ** (-3));
   Show ("abs", abs (-X));
   Show ("Min", Min (X, -X));
   Put_Line (Boolean'Image (X < 0.1) & Boolean'Image (X >= 0.1));

   X := Pi (40);
   Put_Line (To_String (X, Fore => 1, Aft => 40));

   X := 1.0 / 3.0;
   Put_Line (X'Image);
   Put_Line (Big_Real'Image (-X * 1000.0));
   Put_Line ('[' & To_String (X, Fore => 5, Aft => 0) & ']');
   Put_Line ('[' & To_String (X, Aft => 5, Exp => 3) & ']');
   Put_Line ('[' & To_String (10.0 ** 25 * X, Aft => 5, Exp => 4) & ']');
   Put_Line ('[' & To_String (99.9996, Fore => 1, Aft => 3) & ']');

   Read ("12.5E-3");
   Read (" -16#0.8#");
   Read ("1.0E");
   Read ("x");

   Show ("Long_Float 0.1", Floats.To_Big_Real (0.1));
   Put_Line (Boolean'Image (Floats.From_Big_Real (0.1) = 0.1));
   Show ("Money'Last", Moneys.To_Big_Real (Money'Last));
   Put_Line (Moneys.From_Big_Real (-12.34)'Image);
   Show ("one minute", Times.To_Big_Real (Hours'Small));
   begin
      Put_Line (Moneys.From_Big_Real (1000.5)'Image);
   exception
      when Constraint_Error => Put_Line ("1000.5 is no Money");
   end;

   Show ("From_Quotient_String", From_Quotient_String ("-10 / 4"));
   begin
      Show ("1 / 0", To_Big_Integer (1) / 0);
   exception
      when Constraint_Error => Put_Line ("1 / 0 is no good");
   end;
   begin
      Show ("1.0 / 0.0", X / (X - X));
   exception
      when Constraint_Error => Put_Line ("1.0 / 0.0 is no good");
   end;

   Put_Line (Is_Valid (X)'Image & Boolean'Image (Is_Valid (None)));
end Reals;
