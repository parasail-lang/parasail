--  Random numbers and decimal types

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Numerics.Discrete_Random;
with Ada.Numerics.Float_Random;
with Ada.Decimal;
procedure Random_Numbers is
   type Die is range 1 .. 6;
   package Dice is new Ada.Numerics.Discrete_Random (Die);
   G : Dice.Generator;
   Seen : array (Die) of Natural := (others => 0);
   F : Ada.Numerics.Float_Random.Generator;
   S : Dice.State;
   A, B : Die;
   Sum : Float := 0.0;
   type Money is delta 0.01 digits 8;
   type Rate is delta 0.001 digits 8;
   package Money_IO is new Decimal_IO (Money);
   procedure Div is new Ada.Decimal.Divide (Money, Rate, Money, Rate);
   Q : Money;
   R : Rate;
begin
   Dice.Reset (G, 42);
   for I in 1 .. 600 loop
      A := Dice.Random (G);
      Seen (A) := Seen (A) + 1;
   end loop;
   Put_Line (Boolean'Image (for all N of Seen => N in 60 .. 140));
   Dice.Save (G, S);
   A := Dice.Random (G);
   Dice.Reset (G, S);
   B := Dice.Random (G);
   Put_Line (Boolean'Image (A = B));
   Ada.Numerics.Float_Random.Reset (F, 3);
   for I in 1 .. 200 loop
      Sum := Sum + Ada.Numerics.Float_Random.Random (F);
   end loop;
   Put_Line (Boolean'Image (Sum in 80.0 .. 120.0));
   Money_IO.Put (12.34);
   New_Line;
   Div (10.0, 3.0, Q, R);
   Put_Line (Money'Image (Q) & Rate'Image (R));
end Random_Numbers;
