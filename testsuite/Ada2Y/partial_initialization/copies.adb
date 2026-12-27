--  Adjust fails.  In an initialization, the parts that were adjusted are
--  finalized; in an assignment, the others are still adjusted.  Both raise
--  Program_Error (RM 7.6.1(16)).  =N is Adjust, !N is one that fails, and -N
--  is Finalize.
with Ada.Finalization; with Ada.Text_IO; use Ada.Text_IO;
procedure Copies is
   Oops : exception;
   package Parts is
      Bad : Natural := 0;
      type Part is new Ada.Finalization.Controlled with record
         N : Natural := 0;
      end record;
      overriding procedure Adjust (P : in out Part);
      overriding procedure Finalize (P : in out Part);
      type Three is record
         A, B, C : Part;
      end record;
      type List is array (Positive range <>) of Part;
      type Outer is new Part with record
         R : Three;
      end record;
   end Parts;
   package body Parts is
      procedure Show (Kind : Character; N : Natural) is
      begin
         Put (' ' & Kind & Integer'Image (N) (2 .. Integer'Image (N)'Last));
      end Show;
      procedure Adjust (P : in out Part) is
      begin
         if P.N = Bad then
            Show ('!', P.N);
            raise Oops;
         end if;
         Show ('=', P.N);
      end Adjust;
      procedure Finalize (P : in out Part) is
      begin
         Show ('-', P.N);
      end Finalize;
   end Parts;
   use Parts;

   R : Three;
   L : List (1 .. 3);
   O : Outer;

   generic
      with procedure Copy;
      Name : String;
   procedure Try;
   procedure Try is
   begin
      for I in 1 .. 4 loop
         Bad := I;
         Put (Name & ":");
         begin
            Copy;
            Put (" done");
         exception
            when Program_Error => Put (" Program_Error");
         end;
         New_Line;
      end loop;
      Bad := 0;
   end Try;

   procedure Copy_Record is X : Three := R; begin Put (" ;"); end Copy_Record;
   procedure Copy_Array is X : List := L; begin Put (" ;"); end Copy_Array;
   procedure Copy_Outer is X : Outer := O; begin Put (" ;"); end Copy_Outer;
   procedure Slice is
      X : List := L (2 .. 3);
   begin Put (" ;"); end Slice;
   procedure In_Aggregate is
      type Pair is record
         P : Part;
         T : Three;
      end record;
      X : Pair := (L (3), R);
   begin Put (" ;"); end In_Aggregate;
   procedure Assign is
      X : Three;
   begin X := R; Put (" ;"); end Assign;
   procedure Allocate is
      type Ptr is access Three;
      P : Ptr := new Three'(R);
   begin Put (" ;"); end Allocate;

   procedure T1 is new Try (Copy_Record, "record");
   procedure T2 is new Try (Copy_Array, "array");
   procedure T3 is new Try (Copy_Outer, "controlled record");
   procedure T4 is new Try (Slice, "slice");
   procedure T5 is new Try (In_Aggregate, "aggregate");
   procedure T6 is new Try (Assign, "assignment");
   procedure T7 is new Try (Allocate, "allocator");
begin
   R.A.N := 1; R.B.N := 2; R.C.N := 3;
   L (1).N := 1; L (2).N := 2; L (3).N := 3;
   O.N := 3; O.R.A.N := 1; O.R.B.N := 2; O.R.C.N := 4;
   T1; T2; T3; T4; T5; T6; T7;
   New_Line;
end Copies;
