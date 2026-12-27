--  The generic packages of System.Atomic_Operations (RM C.6.1 to C.6.5)
with Ada.Text_IO; use Ada.Text_IO;
with System.Atomic_Operations.Exchange;
with System.Atomic_Operations.Integer_Arithmetic;
with System.Atomic_Operations.Modular_Arithmetic;
with System.Atomic_Operations.Test_And_Set;
procedure Operations is
   type Count is range -100 .. 100 with Atomic;
   type Octet is mod 256 with Atomic;
   type Color is (Red, Green, Blue) with Atomic;
   type Name is access constant Integer with Atomic;

   package Counts is new System.Atomic_Operations.Integer_Arithmetic (Count);
   package Octets is new System.Atomic_Operations.Modular_Arithmetic (Octet);
   package Colors is new System.Atomic_Operations.Exchange (Color);
   package Names is new System.Atomic_Operations.Exchange (Name);
   package Count_Exchange is new System.Atomic_Operations.Exchange (Count);
   use Counts, Octets, Colors, Names, Count_Exchange;

   type Row is array (1 .. 3) of aliased Octet;
   type Pair is record
      Left  : aliased Count := 1;
      Mark  : Character := '*';
      Right : aliased Count := 2;
   end record;

   C, Prior : aliased Count := 10;
   P : Pair;
   R : Row := (250, 251, 252);
   Shade : aliased Color := Red;
   Seen : aliased Color := Green;
   Hello : aliased constant Integer := 11;
   World : aliased constant Integer := 22;
   Text : aliased Name := Hello'Access;
begin
   Atomic_Add (C, 5);
   Atomic_Subtract (C, 20);
   Put_Line (C'Image & Atomic_Fetch_And_Add (C, 7)'Image & C'Image);
   Put_Line (Atomic_Fetch_And_Subtract (C, 1)'Image & C'Image);

   --  Failed and successful comparison
   Put_Line (Atomic_Compare_And_Exchange (C, Prior, 50)'Image & Prior'Image
             & C'Image);
   Put_Line (Atomic_Compare_And_Exchange (C, Prior, 50)'Image & Prior'Image
             & C'Image);

   --  Components, and nothing happens to their neighbors
   Atomic_Add (P.Right, 40);
   Put_Line (P.Left'Image & ' ' & P.Mark & P.Right'Image);
   Atomic_Add (R (2), 10);
   Atomic_Subtract (R (3), 253);
   Put_Line (R (1)'Image & R (2)'Image & R (3)'Image);

   Put_Line (Atomic_Exchange (Shade, Blue)'Image & ' ' & Shade'Image);
   Put_Line (Atomic_Compare_And_Exchange (Shade, Seen, Red)'Image & ' '
             & Seen'Image);
   Put_Line (Atomic_Exchange (Text, World'Access).all'Image & Text.all'Image);

   begin
      C := 90;
      Atomic_Add (C, 11);
      Put_Line ("no exception");
   exception
      when Constraint_Error => Put_Line ("Constraint_Error" & C'Image);
   end;

   Put_Line (Counts.Is_Lock_Free (C)'Image & ' '
             & Colors.Is_Lock_Free (Shade)'Image);
end Operations;
