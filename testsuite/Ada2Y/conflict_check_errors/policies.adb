--  The pragma Conflict_Check_Policy and the aspect Parallel_Calls
procedure Policies is
   pragma Conflict_Check_Policy (No_Conflict_Checks);

   package Safe is
      type Counter is limited private with Parallel_Calls;
      procedure Add (C : in out Counter) with Parallel_Calls;
      function Value (C : Counter) return Natural;     --  not Parallel_Calls
      type Gauge is limited private with Parallel_Calls;
      procedure Set (G : in out Gauge; To : Integer) with Parallel_Calls;
      type Plain is limited private with Parallel_Calls => False;
      procedure Set (P : in out Plain; To : Integer);
   private
      protected type Counter is
         procedure Bump;
         function Get return Natural;
      private
         Count : Natural := 0;
      end Counter;
      type Gauge is limited record
         Level : Integer := 0;
      end record;
      type Plain is limited record
         Level : Integer := 0;
      end record;
   end Safe;

   package body Safe is
      protected body Counter is
         procedure Bump is
         begin
            Count := Count + 1;
         end Bump;
         function Get return Natural is (Count);
      end Counter;
      procedure Add (C : in out Counter) is
      begin
         C.Bump;
      end Add;
      function Value (C : Counter) return Natural is (C.Get);
      procedure Set (G : in out Gauge; To : Integer) is
      begin
         G.Level := To;
      end Set;
      procedure Set (P : in out Plain; To : Integer) is
      begin
         P.Level := To;
      end Set;
   end Safe;

   package Unsafe is
      type Gauge is limited private with Parallel_Calls;
      procedure Set (G : in out Gauge; To : Integer);        --  ERROR
      function Level (G : Gauge) return Integer;             --  ERROR
   private
      type Gauge is limited record
         Level : Integer := 0;
      end record;
   end Unsafe;

   package body Unsafe is
      procedure Set (G : in out Gauge; To : Integer) is
      begin
         G.Level := To;
      end Set;
      function Level (G : Gauge) return Integer is (G.Level);
   end Unsafe;

   procedure Twice is
      pragma Conflict_Check_Policy
        (No_Tasking_Conflict_Checks, All_Tasking_Conflict_Checks);  --  ERROR
      pragma Conflict_Check_Policy (Some_Conflict_Checks);          --  ERROR
   begin
      if True then
         pragma Conflict_Check_Policy (No_Conflict_Checks);         --  ERROR
         null;
      end if;
   end Twice;

   task Worker is
      pragma Conflict_Check_Policy (No_Conflict_Checks);            --  ERROR
   end Worker;
   task body Worker is
      pragma Conflict_Check_Policy (No_Conflict_Checks);
   begin
      null;
   end Worker;
begin
   Twice;
end Policies;
