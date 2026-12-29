--  A component of an aggregate raises an exception.  The components that are
--  done are finalized.  *N is a new object with number N, and -N is Finalize.
--  The number of copies of an object is up to the implementation (RM 7.6(21)),
--  so this program shows the objects that were not finalized, and in most
--  cases not the order.
with Ada.Finalization; with Ada.Text_IO; use Ada.Text_IO;
procedure Aggregates is
   Oops : exception;

   package Parts is
      Live : array (0 .. 9) of Integer := (others => 0);
      Bad  : Integer := 0;
      type Part is new Ada.Finalization.Controlled with record
         N : Natural := 0;
      end record;
      overriding procedure Adjust (P : in out Part);
      overriding procedure Finalize (P : in out Part);
      function Make (N : Natural) return Part;
      --  Raise Oops if N = Bad
      function Same (P : Part) return Part is (P);

      type Three is record
         A, B, C : Part;
      end record;
      type List is array (Positive range <>) of Part;
      type Both is record
         L : List (1 .. 2);
         R : Three;
         P : Part;
      end record;
      type Extended is new Part with record
         C, D : Part;
      end record;
      overriding function Make (N : Natural) return Extended is
        (Part'(Make (N)) with C | D => <>);
      overriding function Same (P : Extended) return Extended is (P);
      type Any is access Part'Class;
      type Three_Ptr is access Three;
      type Holder (Size : Natural) is record
         L : List (1 .. Size);
         P : Part;
      end record;
   end Parts;

   package body Parts is
      procedure Adjust (P : in out Part) is
      begin
         Live (P.N) := Live (P.N) + 1;
      end Adjust;
      procedure Finalize (P : in out Part) is
      begin
         Live (P.N) := Live (P.N) - 1;
      end Finalize;
      function Make (N : Natural) return Part is
      begin
         if N = Bad then
            raise Oops;
         end if;
         Live (N) := Live (N) + 1;
         return (Ada.Finalization.Controlled with N => N);
      end Make;
   end Parts;
   use Parts;

   procedure Check (Name : String; Num : Natural) is
      OK : Boolean := True;
   begin
      Put (Name & Num'Image & ":");
      for I in 1 .. 9 loop
         if Live (I) /= 0 then
            Put (I'Image & " has" & Live (I)'Image);
            OK := False;
            Live (I) := 0;
         end if;
      end loop;
      Put_Line (if OK then " balanced" else "");
   end Check;

   procedure A_Record is
      X : Three := (Make (1), Make (2), Make (3));
   begin null; end A_Record;
   procedure Out_Of_Order is
      X : Three := (C => Make (1), A => Make (2), B => Make (3));
   begin null; end Out_Of_Order;
   procedure With_Copy is
      V : Part := Make (1);
      X : Three := (V, Make (2), Same (Make (3)));
   begin null; end With_Copy;
   procedure Positional is
      X : List := (Make (1), Make (2), Make (3));
   begin null; end Positional;
   procedure Named is
      X : List (1 .. 5) := (1 => Make (1), 2 | 4 => Make (2), others => Make (3));
   begin null; end Named;
   procedure Iterated is
      X : List := (for I in 1 .. 4 => Make (I));
   begin null; end Iterated;
   procedure Iterated_Later is
      X : List := (1 => Make (3), 2 => Make (4)) & (for I in 1 .. 2 => Make (I));
   begin null; end Iterated_Later;
   procedure Mixed is
      X : Both := (L => (Make (1), Make (2)),
                   R => (Make (3), Make (4), Make (5)),
                   P => Make (6));
   begin null; end Mixed;
   procedure An_Extension is
      X : Extended := (Make (1) with C => Make (2), D => Make (3));
   begin null; end An_Extension;
   procedure With_Default is
      X : Extended := (Part with C => Make (2), D => Make (3));
   begin null; end With_Default;
   procedure Class_Wide is
      X : Part'Class := Part'Class
        (Extended'(Make (1) with C => Make (2), D => Make (3)));
   begin null; end Class_Wide;
   function Result return Three is ((Make (1), Make (2), Make (3)));
   procedure As_Operand is
      procedure Use_It (X : Three; Y : Part) is null;
   begin
      Use_It ((Make (1), Make (2), Make (3)), Make (4));
   end As_Operand;
   procedure Assigned is
      X : Three;
   begin
      X := (Make (1), Make (2), Make (3));
      X := Result;
   end Assigned;
   procedure In_Branches is
      X : Three :=
        (if Bad = 1 then (Make (2), Make (1), Make (3))
         else (Make (1), (if Bad = 9 then X.A else Make (2)), Make (3)));
   begin null; end In_Branches;
   procedure Discriminated is
      X : Holder := (2, (Make (1), Make (2)), Make (3));
   begin null; end Discriminated;
   procedure Wrong_Length is
      N : Natural := 2;
      X : List (1 .. 3) := (if Bad = 1 then (1 .. N => Make (2))
                            else (1 .. N + 1 => Make (1)));
   begin null;
   exception when others => Put_Line ("wrong place");
   end Wrong_Length;
   procedure Extended_Return is
      function F return Three is
      begin
         return R : Three do
            R.A := Make (1);
            R.B := Make (2);
            R.C := Make (3);
         end return;
      end F;
      X : Three := F;
   begin null; end Extended_Return;

   generic
      with procedure Declare_One;
      Name : String;
      Last : Positive;
   procedure Try;
   procedure Try is
   begin
      for I in 1 .. Last + 1 loop
         Bad := I;
         begin
            Declare_One;
         exception
            when Oops => null;
            when Constraint_Error => Put ("wrong length, ");
         end;
         Bad := 0;
         Check (Name, I);
      end loop;
   end Try;
   procedure T1 is new Try (A_Record, "record", 3);
   procedure T2 is new Try (Out_Of_Order, "out of order", 3);
   procedure T3 is new Try (With_Copy, "with a copy", 3);
   procedure T4 is new Try (Positional, "positional", 3);
   procedure T5 is new Try (Named, "named", 3);
   procedure T6 is new Try (Iterated, "iterated", 4);
   procedure T7 is new Try (Iterated_Later, "concatenated", 4);
   procedure T8 is new Try (Mixed, "mixed", 6);
   procedure T9 is new Try (An_Extension, "extension", 3);
   procedure T10 is new Try (With_Default, "default ancestor", 3);
   procedure T11 is new Try (Class_Wide, "class-wide", 3);
   procedure T12 is new Try (As_Operand, "operand", 4);
   procedure T13 is new Try (Assigned, "assignment", 3);
   procedure T14 is new Try (In_Branches, "branches", 3);
   procedure T15 is new Try (Discriminated, "discriminant", 3);
   procedure T16 is new Try (Wrong_Length, "wrong length", 2);
   procedure T17 is new Try (Extended_Return, "extended return", 3);
begin
   T1; T2; T3; T4; T5; T6; T7; T8; T9; T10; T11; T12; T13; T14; T15; T16; T17;
end Aggregates;
