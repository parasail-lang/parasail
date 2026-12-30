--  Actual types for formal scalar types, RM 12.5.2
procedure Scalar_Types is
   type Color is (Red, Green, Blue);
   type Small is range 1 .. 10;
   type Byte is mod 256;
   type Real is digits 6;
   type Volt is delta 0.125 range 0.0 .. 100.0;
   type Money is delta 0.01 digits 9;
   type New_Color is new Color;
   subtype Warm is New_Color range Red .. Green;

   package P is
      type Hidden is private;
      type Hidden_Real is private;
      procedure In_Spec;
   private
      type Hidden is range 1 .. 5;
      type Hidden_Real is digits 5;
   end P;

   generic
      type T is (<>);
   package Discretes is
   end Discretes;
   generic
      type T is range <>;
   package Signeds is
   end Signeds;
   generic
      type T is mod <>;
   package Modulars is
   end Modulars;
   generic
      type T is digits <>;
   package Reals is
   end Reals;
   generic
      type T is delta <>;
   package Fixeds is
   end Fixeds;
   generic
      type T is delta <> digits <>;
   package Decimals is
   end Decimals;

   package body P is
      package D1 is new Discretes (Hidden);           --  OK
      package D2 is new Signeds (Hidden);             --  OK
      package D3 is new Reals (Hidden_Real);          --  OK
      procedure In_Spec is null;
   end P;

   package D1 is new Discretes (Warm);                --  OK
   package D2 is new Discretes (Byte);                --  OK
   package D3 is new Discretes (Character);           --  OK
   package D4 is new Discretes (Boolean);             --  OK
   package D5 is new Discretes (Real);                --  ERROR:
   package D6 is new Discretes (P.Hidden);            --  ERROR:
   package D7 is new Discretes (String);              --  ERROR:
   package D8 is new Discretes (Duration);            --  ERROR:

   package S1 is new Signeds (Positive);              --  OK
   package S2 is new Signeds (Small'Base);            --  OK
   package S3 is new Signeds (Byte);                  --  ERROR:
   package S4 is new Signeds (Color);                 --  ERROR:

   package M1 is new Modulars (Byte);                 --  OK
   package M2 is new Modulars (Integer);              --  ERROR:

   package R1 is new Reals (Float);                   --  OK
   package R2 is new Reals (Volt);                    --  ERROR:
   package R3 is new Reals (P.Hidden_Real);           --  ERROR:
   package R4 is new Reals (Integer);                 --  ERROR:

   package F1 is new Fixeds (Duration);               --  OK
   package F2 is new Fixeds (Money);                  --  ERROR:
   package F3 is new Fixeds (Real);                   --  ERROR:
   package C1 is new Decimals (Money);                --  OK
   package C2 is new Decimals (Volt);                 --  ERROR:

   generic
      type Any is private;
      type Discrete is (<>);
      type Int is range <>;
      type Dec is delta <> digits <>;
   package Outer is
      package D1 is new Discretes (Int);              --  OK
      package D2 is new Discretes (Any);              --  ERROR:
      package S1 is new Signeds (Int);                --  OK
      package S2 is new Signeds (Discrete);           --  ERROR:
      package F1 is new Fixeds (Dec);                 --  ERROR:
   end Outer;
begin
   null;
end Scalar_Types;
