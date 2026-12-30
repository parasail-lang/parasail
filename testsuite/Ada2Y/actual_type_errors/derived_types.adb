--  Actual types for formal derived types, RM 12.5.1
procedure Derived_Types is
   type Shape is tagged record
      C : Integer := 0;
   end record;
   type Circle is new Shape with null record;
   type Other is tagged null record;
   type Small is range 1 .. 10;
   type Smaller is new Small;
   subtype Low is Smaller range 1 .. 3;
   subtype Digit is Integer range 0 .. 9;
   type Vector is array (Positive range <>) of Integer;
   type My_Vector is new Vector;
   subtype Three is Vector (1 .. 3);
   subtype Also_Three is Vector (1 .. 3);
   subtype Four is Vector (1 .. 4);
   type Disc (N : Natural) is record
      C : Integer := 0;
   end record;
   type My_Disc is new Disc;
   subtype Disc_5 is Disc (5);

   package P is
      type Root is tagged null record;
      type Hidden is new Root with private;
      type Priv is private;
   private
      type Middle is new Root with null record;
      type Hidden is new Middle with null record;
      type Priv is new Small;
   end P;

   generic
      type T is new Shape with private;
   package Shapes is
   end Shapes;
   generic
      type T is new Small;
   package Smalls is
   end Smalls;
   generic
      type T is new Digit;
   package Digits_Only is
   end Digits_Only;
   generic
      type T is new Vector;
   package Vectors is
   end Vectors;
   generic
      type T is new Three;
   package Threes is
   end Threes;
   generic
      type T is new Disc;
   package Discs is
   end Discs;
   generic
      type T is new P.Root with private;
   package Roots is
   end Roots;

   package S1 is new Shapes (Circle);                 --  OK
   package S2 is new Shapes (Shape);                  --  OK
   package S3 is new Shapes (Other);                  --  ERROR:
   package S4 is new Shapes (Integer);                --  ERROR:

   package M1 is new Smalls (Low);                    --  OK
   package M2 is new Smalls (Integer);                --  ERROR:
   package M3 is new Smalls (P.Priv);                 --  ERROR:

   package I1 is new Digits_Only (Digit);             --  OK
   package I2 is new Digits_Only (Positive);          --  ERROR:

   package V1 is new Vectors (My_Vector);             --  OK
   package V2 is new Vectors (Three);                 --  ERROR:
   package V3 is new Vectors (String);                --  ERROR:
   package W1 is new Threes (Also_Three);             --  OK
   package W2 is new Threes (Vector);                 --  ERROR:
   package W3 is new Threes (Four);                   --  ERROR:

   package D1 is new Discs (My_Disc);                 --  OK
   package D2 is new Discs (Disc_5);                  --  ERROR:

   package R1 is new Roots (P.Hidden);                --  OK
begin
   null;
end Derived_Types;
