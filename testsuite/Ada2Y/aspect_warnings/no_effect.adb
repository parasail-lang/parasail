with Ada.Text_IO; use Ada.Text_IO;
procedure No_Effect is
   --  Aspects that are known, but have no effect yet, and others that have
   package Counters is
      type Counter is private
        with Type_Invariant => Value (Counter) >= 0,          --  Warning
             Default_Initial_Condition => Value (Counter) = 0;  --  Warning
      function Value (C : Counter) return Integer;
      procedure Step (C : in out Counter)
        with Post => Value (C) = Value (C)'Old + 1;           --  Checked
   private
      type Counter is record
         N : Integer := 0;
      end record with Size => 64, Pack;
      function Value (C : Counter) return Integer is (C.N);
   end Counters;

   package body Counters is
      procedure Step (C : in out Counter) is
      begin
         C.N := C.N + 1;
      end Step;
   end Counters;

   type Operation is access procedure (N : Integer)
     with Pre => N > 0;                                       --  Warning
   type Money is delta 0.1 range 0.0 .. 10.0 with Small => 0.05;  --  Warning
   type Weight is delta 0.1 range 0.0 .. 10.0;
   for Weight'Small use 0.05;                                 --  Warning

   protected Gate with Priority => 5 is                       --  Warning
      procedure Set (N : Integer) with Pre => N > 0;          --  Warning
      entry Pass (N : Integer) with Pre => N > 0;             --  Warning
   private
      Is_Open : Boolean := True;
   end Gate;

   protected body Gate is
      procedure Set (N : Integer) is
      begin
         Is_Open := N > 0;
      end Set;
      entry Pass (N : Integer) when Is_Open is
      begin
         null;
      end Pass;
   end Gate;

   procedure Stop with No_Return => False;                    --  Fine
   procedure Stop is null;

   procedure Halt with No_Return, Inline;                     --  Warning
   procedure Halt is
   begin
      raise Program_Error;
   end Halt;

   generic
      with procedure Action (N : Integer) with Pre => N > 0;  --  Warning
   procedure Twice (N : Integer) with Pre => N > 1;           --  Checked
   procedure Twice (N : Integer) is
   begin
      Action (N);
      Action (N);
   end Twice;

   V : Integer := 1 with Volatile, Alignment => 8;            --  Warning
   C : Counters.Counter;
begin
   Counters.Step (C);
   Gate.Set (1);
   Gate.Pass (1);
   Stop;
   V := V + Counters.Value (C);
   Put_Line (V'Image);
end No_Effect;
