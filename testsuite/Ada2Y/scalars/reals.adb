--  Floating point and fixed point

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Numerics.Elementary_Functions;
use Ada.Numerics.Elementary_Functions;
procedure Reals is
   type Money is delta 0.01 digits 10;
   type Volt is delta 0.125 range 0.0 .. 255.0;
   subtype Percent is Float range 0.0 .. 100.0;

   package Real_IO is new Float_IO (Float);
   package Money_IO is new Decimal_IO (Money);

   Price : Money := 12.50;
   V : Volt := 1.5;
   P : Percent := 50.0;

   procedure Show (X : Float) is
   begin
      Real_IO.Put (X, Fore => 4, Aft => 3, Exp => 0);
      New_Line;
   end Show;
begin
   Show (1.0 / 3.0);
   Show (2.0 ** 5);
   Show (2.0 ** (-2));
   Show (Sqrt (2.0));
   Show (Float (7) / 2.0);
   Show (Float'Rounding (2.5));
   Show (Float'Truncation (-2.7));
   Show (Float'Floor (-2.2));
   Show (Float'Ceiling (2.2));
   Put_Line (Integer (2.5)'Image & Integer (-2.5)'Image
             & Integer (3.49)'Image);
   Price := Price * 3;
   Money_IO.Put (Price, Fore => 5);
   New_Line;
   Money_IO.Put (Price / 4, Fore => 5);
   New_Line;
   V := V + 0.25;
   Show (Float (V));
   Show (Float (V * V));
   begin
      P := P * 3.0;
      Show (P);
   exception
      when Constraint_Error => Put_Line ("not a percentage");
   end;
   Put_Line (Boolean'Image (P in 49.0 .. 51.0));
end Reals;
