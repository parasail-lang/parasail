--  Operators as actual parameters of instances, for types that are declared
--  in a library package and in a package within a subprogram
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Ordered_Sets;
with Keys;
procedure Operators is
   package Local is
      type Key is new Integer;
      function "<" (L, R : Key) return Boolean is (Integer (L) > Integer (R));
      function "+" (L, R : Key) return Key is (Key (Integer (L) * 10));
      type Plain is new Integer;
      type Pair is record A, B : Integer; end record;
      function "<" (L, R : Pair) return Boolean is (L.B < R.B);
   end Local;

   generic
      type T is private;
      with function "<" (L, R : T) return Boolean is <>;
   function Less (A, B : T) return Boolean;
   function Less (A, B : T) return Boolean is (A < B and not (B < A));

   generic
      type T is private;
      with function "+" (L, R : T) return T is <>;
      with function "<" (L, R : T) return Boolean;
   function Sum (A, B : T) return T;
   function Sum (A, B : T) return T is (if A < B then A + B else B + A);

   function Never (L, R : Local.Key) return Boolean is (False);

   procedure With_Use is
      use Local, Keys;
      function L1 is new Less (Local.Key);
      function L2 is new Less (Keys.Key);
      function L3 is new Less (Plain);
      function L4 is new Less (Pair);
      function S1 is new Sum (Local.Key, "<" => "<");
      function S2 is new Sum (Plain, "<" => "<");
   begin
      Put_Line (L1 (1, 2)'Image & L1 (2, 1)'Image & L2 (1, 2)'Image
        & L3 (1, 2)'Image & L4 ((2, 1), (1, 2))'Image);
      Put_Line (S1 (1, 2)'Image & S2 (1, 2)'Image);
   end With_Use;

   procedure With_Use_Type is
      use type Local.Key, Keys.Key, Local.Plain, Local.Pair;
      function L1 is new Less (Local.Key);
      function L2 is new Less (Keys.Key);
      function L3 is new Less (Local.Plain);
      function L4 is new Less (Local.Pair);
      function S1 is new Sum (Local.Key, "<" => ">");
   begin
      Put_Line (L1 (1, 2)'Image & L1 (2, 1)'Image & L2 (1, 2)'Image
        & L3 (1, 2)'Image & L4 ((2, 1), (1, 2))'Image & S1 (1, 2)'Image);
   end With_Use_Type;

   procedure With_Names is
      function L1 is new Less (Local.Key, Local."<");
      function L2 is new Less (Local.Key, Never);
      function L3 is new Less (Local.Key, Local.">");
      function L4 is new Less (Keys.Key, Keys."<");
   begin
      Put_Line (L1 (1, 2)'Image & L2 (2, 1)'Image & L3 (2, 1)'Image
        & L4 (1, 2)'Image);
   end With_Names;

   procedure With_Containers is
      use Local;
      package Maps is new Ada.Containers.Ordered_Maps (Local.Key, Integer);
      package Sets is new Ada.Containers.Ordered_Sets (Pair);
      M : Maps.Map;
      S : Sets.Set;
   begin
      for I in 1 .. 4 loop
         M.Insert (Local.Key (I), I * I);
         S.Insert ((I, 10 - I));
      end loop;
      for C in M.Iterate loop
         Put (Maps.Key (C)'Image & Maps.Element (C)'Image);
      end loop;
      for P of S loop
         Put (P.A'Image);
      end loop;
      New_Line;
   end With_Containers;
begin
   With_Use;
   With_Use_Type;
   With_Names;
   With_Containers;
end Operators;
