with Ada.Text_IO; use Ada.Text_IO;
procedure Values is
   --  The small of ordinary fixed point types (RM 3.5.9, 3.5.10).  All values
   --  are multiples of it, so that no rounding is involved.

   type By_Default is delta 0.1 range -10.0 .. 10.0;       --  1/16
   type Tenths is delta 0.5 range -100.0 .. 100.0 with Small => 0.1;
   type Quarters is delta 0.5 range -100.0 .. 100.0 with Small => 0.25;
   type Fine is delta 0.1 range -1000.0 .. 1000.0 with Small => 0.025;

   type Angle is delta 1.0 range 0.0 .. 360.0;
   Steps : constant := 1024;                               --  After the type
   Full  : constant := 360.0;
   for Angle'Small use Full / Steps;

   Half : constant := Tenths'Small / 2;
   type Halves is delta 0.1 range 0.0 .. 1.0 with Small => Half;
   type New_Tenths is new Tenths range 0.0 .. 5.0;

   procedure Show (Name : String; X : Long_Float) is
   begin
      Put_Line (Name & Long_Long_Integer (X * 1.0E6)'Image);
   end Show;

   generic
      type T is delta <>;
   procedure Show_Type (Name : String);

   procedure Show_Type (Name : String) is
      X : T := 0.0;
   begin
      Show (Name & "'Small", T'Small);
      Show (Name & "'Delta", T'Delta);
      for I in 1 .. 5 loop
         X := X + T'Small;
      end loop;
      Show ("  5 times", Long_Float (X));
      Show ("  Pred", Long_Float (T'Pred (X)));
   end Show_Type;

   procedure Show_Default is new Show_Type (By_Default);
   procedure Show_Tenths is new Show_Type (Tenths);
   procedure Show_Angle is new Show_Type (Angle);
   procedure Show_Halves is new Show_Type (Halves);
   procedure Show_New is new Show_Type (New_Tenths);

   X : Tenths := 1.3;
   Y : Quarters := 2.25;
   Z : Fine;
begin
   Show_Default ("By_Default");
   Show_Tenths ("Tenths");
   Show_Angle ("Angle");
   Show_Halves ("Halves");
   Show_New ("New_Tenths");

   Z := X * Y;
   Show ("X * Y", Long_Float (Z));
   Z := X / 0.1;                           --  The types differ
   Show ("X / 0.1", Long_Float (Z));
   Z := 2.0 * X;
   Show ("2.0 * X", Long_Float (Z));
   X := Tenths (Y * 2);
   Show ("Y * 2", Long_Float (X));
   Put_Line (Boolean'Image (X = 4.5) & X'Image);

   begin
      X := 99.9;
      X := X + 0.1;
      Put_Line (X'Image);
      X := X + 0.1;
      Put_Line ("No exception");
   exception
      when Constraint_Error => Put_Line ("Constraint_Error");
   end;
end Values;
