--  Ada.Numerics.Big_Numbers.Big_Integers (RM A.5.6)

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Numerics.Big_Numbers.Big_Integers;
use  Ada.Numerics.Big_Numbers.Big_Integers;
procedure Integers is

   Large : constant := 2 ** 100;
   --  The predefined "**", although that of Big_Integer is visible too

   function Factorial (N : Natural) return Big_Integer is
     (if N = 0 then 1 else To_Big_Integer (N) * Factorial (N - 1));

   procedure Show (Name : String; X : Big_Integer) is
   begin
      Put_Line (Name & " = " & To_String (X));
   end Show;

   procedure Divide (L, R : Big_Integer) is
   begin
      Put_Line
        (To_String (L) & " by " & To_String (R) & ":" & Big_Integer'Image (L / R)
           & Big_Integer'Image (L rem R)
           & Big_Integer'Image (L mod R));
   exception
      when Constraint_Error => Put_Line ("Constraint_Error");
   end Divide;

   procedure Read (Str : String) is
   begin
      Put_Line ('"' & Str & '"' & Big_Integer'Image (From_String (Str)));
   exception
      when Constraint_Error => Put_Line ('"' & Str & '"' & " is no good");
   end Read;

   type Byte is mod 2 ** 8;
   package Bytes is new Unsigned_Conversions (Byte);
   type Small is range -100 .. 100;
   package Smalls is new Signed_Conversions (Small);

   type Cents is new Big_Integer;
   Price : Cents := 1_99;

   Sum : Big_Integer := 0;
   None : Big_Integer;
begin
   Show ("30!", Factorial (30));
   Show ("100!", Factorial (100));
   Show ("100!/98!", Factorial (100) / Factorial (98));
   Show ("Large", Large);
   for N in -3 .. 3 loop
      Sum := Sum + To_Big_Integer (N) ** 41;
      Put_Line (Sum'Image);
   end loop;

   Divide (10 ** 30 + 7, 10 ** 15);
   Divide (-(10 ** 30) - 7, 10 ** 15);
   Divide (10 ** 30 + 7, -(10 ** 15));
   Divide (-7, 2);
   Divide (1, 0);

   Show ("gcd", Greatest_Common_Divisor (2 ** 70 * 3 ** 5, 6 ** 30));
   Show ("gcd", Greatest_Common_Divisor (-12, 18));
   Show ("Min", Min (10 ** 20, -(10 ** 21)));
   Show ("Max", Max (10 ** 20, -(10 ** 21)));
   Put_Line (In_Range (10 ** 20, 0, 10 ** 21)'Image);

   Put_Line ('[' & To_String (255, Width => 10, Base => 16) & ']');
   Put_Line ('[' & To_String (-(2 ** 80), Base => 2) & ']');
   Put_Line ('[' & To_String (-42, Width => 6) & ']');

   Read ("  12_345_678_901_234_567_890");
   Read ("-16#FFFF_FFFF_FFFF_FFFF_FFFF#");
   Read ("+5");
   Read ("");
   Read ("12a");
   Read ("1__2");
   Read ("2#12#");

   Put_Line (Bytes.From_Big_Integer (200)'Image);
   Put_Line (Smalls.From_Big_Integer (-100)'Image);
   begin
      Put_Line (Bytes.From_Big_Integer (256)'Image);
   exception
      when Constraint_Error => Put_Line ("256 is no Byte");
   end;
   begin
      Put_Line (To_Integer (10 ** 30)'Image);
   exception
      when Constraint_Error => Put_Line ("10 ** 30 is no Integer");
   end;

   Price := Price * 10 ** 20;
   Put_Line (Price'Image & Cents'Image (-Price) & ' ' & To_String (Price));

   Put_Line (Is_Valid (Sum)'Image & Boolean'Image (Is_Valid (None)));
   begin
      Show ("None + 1", None + 1);
   exception
      when Program_Error => Put_Line ("None is not valid");
   end;
end Integers;
