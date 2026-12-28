with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Conversions is
   --  Conversions, views and inherited operations
   package P is
      type Root is tagged private;
      function Value (R : Root) return Integer;
      procedure Set (R : in out Root; N : Integer);
      procedure Clear (R : out Root);
      procedure Look (R : Root) is null;
      package Tools is
         function Make (N : Integer) return Root;
      end Tools;
   private
      type Root is tagged record N : Integer := 0; end record;
      function Value (R : Root) return Integer is (R.N);
   end P;
   package body P is
      package body Tools is
         function Make (N : Integer) return Root is ((N => N));
      end Tools;
      procedure Set (R : in out Root; N : Integer) is begin R.N := N; end Set;
      procedure Clear (R : out Root) is begin R.N := 0; end Clear;
   end P;

   package Q is
      type Mid is new P.Root with private
        with Type_Invariant => Value (Mid) <= Limit (Mid);
      function Limit (M : Mid) return Integer;
      procedure Extend (M : in out Mid; N : Integer);
      procedure Pass (N : Integer; To_Class : Boolean);
      procedure Inside;
   private
      type Mid is new P.Root with record L : Integer := 10; end record;
      function Limit (M : Mid) return Integer is (M.L);
   end Q;
   package body Q is
      procedure Extend (M : in out Mid; N : Integer) is
      begin M.L := N; end Extend;
      procedure See (M : Mid'Class) is null;
      procedure Pass (N : Integer; To_Class : Boolean) is
         M : Mid;
      begin
         P.Set (P.Root (M), N);
         if To_Class then
            See (Mid'Class (M));
         end if;
      end Pass;
      procedure Inside is
         M : Mid;
      begin
         P.Set (P.Root (M), 99);
         --  No check within the scope of the type
         P.Root (M) := P.Tools.Make (98);
         P.Set (P.Root (M), 1);
      end Inside;
   end Q;

   package R is
      type Leaf is new Q.Mid with record C : Integer := 0; end record;
   end R;
   use P, Q, R;

   generic
      with procedure Action (N : Integer);
   procedure Try (Name : String);
   procedure Try (Name : String) is
   begin
      for K in 1 .. 2 loop
         begin
            Action (if K = 1 then 10 else 11);
            Put_Line (Name & (if K = 1 then ", good" else ", bad")
                      & ": no exception");
         exception
            when Assertion_Error =>
               Put_Line (Name & (if K = 1 then ", good" else ", bad")
                         & ": exception");
         end;
      end loop;
   end Try;

   procedure A1 (N : Integer) is X : Mid; begin Set (Root (X), N); end A1;
   procedure A2 (N : Integer) is X : Mid; begin Root (X).Set (N); end A2;
   procedure A3 (N : Integer) is X : Mid; begin Set (X, N); end A3;
   procedure A4 (N : Integer) is X : Mid; begin X.Set (N); end A4;
   procedure A5 (N : Integer) is
      X : Mid;
   begin
      Root (X) := Tools.Make (N);
   end A5;
   procedure A6 (N : Integer) is X : Leaf; begin Set (Root (X), N); end A6;
   procedure A7 (N : Integer) is
      X : Leaf;
   begin
      Root (X) := Tools.Make (N);
   end A7;
   procedure A8 (N : Integer) is begin Pass (N, True); end A8;
   procedure A9 (N : Integer) is begin Pass (N, False); end A9;
   procedure A10 (N : Integer) is
      X : Mid;
      Y : Root renames Root (X);
   begin
      Set (Y, N);
      --  Not a view conversion
      Clear (Root (X));
      Look (Root (X));
      Extend (Mid (X), N);
   end A10;
   procedure T1 is new Try (A1);
   procedure T2 is new Try (A2);
   procedure T3 is new Try (A3);
   procedure T4 is new Try (A4);
   procedure T5 is new Try (A5);
   procedure T6 is new Try (A6);
   procedure T7 is new Try (A7);
   procedure T8 is new Try (A8);
   procedure T9 is new Try (A9);
   procedure T10 is new Try (A10);
begin
   T1 ("view as a parameter");
   T2 ("view as a prefix");
   T3 ("inherited operation");
   T4 ("inherited operation, prefixed");
   T5 ("assignment to a view");
   T6 ("two levels");
   T7 ("assignment, two levels");
   T8 ("class-wide type");
   T9 ("within the package");
   T10 ("renaming");
   Inside;
   Put_Line ("done");
end Conversions;
