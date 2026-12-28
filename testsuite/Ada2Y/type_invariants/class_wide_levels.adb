with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Class_Wide_Levels is
   --  Class-wide invariants with several levels of derivation, discriminants,
   --  and operations that are overridden in the private part
   package P is
      type Root is tagged private
        with Type_Invariant'Class => Value (Root) < Bound (Root);
      function Value (R : Root) return Integer;
      function Bound (R : Root) return Integer;
      procedure Set (R : in out Root; N : Integer);
      function Make (N : Integer) return Root;
      type Sized (Max : Natural) is tagged private
        with Type_Invariant'Class => Used (Sized) <= Sized.Max;
      function Used (S : Sized) return Integer;
      procedure Fill (S : in out Sized; N : Integer);
   private
      type Root is tagged record N : Integer := 0; end record;
      function Value (R : Root) return Integer is (R.N);
      function Bound (R : Root) return Integer is (10);
      function Make (N : Integer) return Root is ((N => N));
      type Sized (Max : Natural) is tagged record
         N : Integer := 0;
      end record;
      function Used (S : Sized) return Integer is (S.N);
   end P;
   package body P is
      procedure Set (R : in out Root; N : Integer) is begin R.N := N; end Set;
      procedure Fill (S : in out Sized; N : Integer) is begin S.N := N; end Fill;
   end P;
   --  Second and third level
   package Q is
      type Second is new P.Root with private
        with Type_Invariant'Class => Value (Second) /= 7;
      function Bound (R : Second) return Integer is (20);
      type Third is new Second with private;
      procedure Set (R : in out Third; N : Integer);
      function Bound (R : Third) return Integer is (30);
      function Make (N : Integer) return Third;
      function Make (N : Integer) return Second;
      type Fixed is new P.Sized (Max => 5) with private;
      procedure Fill (S : in out Fixed; N : Integer);
   private
      type Second is new P.Root with null record;
      --  An operation that is overridden in the private part
      procedure Set (R : in out Second; N : Integer);
      type Third is new Second with null record;
      type Fixed is new P.Sized (Max => 5) with null record;
   end Q;
   package body Q is
      V : Integer := 0;
      procedure Set (R : in out Second; N : Integer) is
      begin R := (P.Make (0) with null record); V := N; P.Set (P.Root (R), 7); end Set;
      procedure Set (R : in out Third; N : Integer) is
      begin
         R := (Second'(P.Make (N) with null record) with null record);
      end Set;
      function Make (N : Integer) return Third is
        (Second'(P.Make (N) with null record) with null record);
      function Make (N : Integer) return Second is (P.Make (N) with null record);
      procedure Fill (S : in out Fixed; N : Integer) is
      begin P.Fill (P.Sized (S), N); end Fill;
   end Q;
   use P, Q;
   procedure Report (S : String) is begin Put_Line (S); end Report;
begin
   declare X : Root; begin Set (X, 9); Report ("1 ok"); Set (X, 10); Report ("1 wrong");
   exception when Assertion_Error => Report ("1 raised"); end;
   declare X : Second; begin X.Set (3); Report ("2 wrong");
   exception when Assertion_Error => Report ("2 raised"); end;
   declare X : Third; begin X.Set (8); Report ("3 ok"); X.Set (7); Report ("3 wrong");
   exception when Assertion_Error => Report ("3 raised"); end;
   declare X : Sized (3); begin Fill (X, 3); Report ("4 ok"); Fill (X, 4); Report ("4 wrong");
   exception when Assertion_Error => Report ("4 raised"); end;
   declare X : Fixed; begin Fill (X, 5); Report ("5 ok"); Fill (X, 6); Report ("5 wrong");
   exception when Assertion_Error => Report ("5 raised"); end;
   declare X : Second := Make (6); begin Report ("6 ok"); X := Make (7); Report ("6 wrong");
   exception when Assertion_Error => Report ("6 raised"); end;
   declare
      type Local is new Root with record C : Integer := 1; end record;
      function Make (N : Integer) return Local is (Root'(Make (N)) with C => 2);
      X : Local;
   begin
      Report ("7 ok" & Value (X)'Image);
   end;
end Class_Wide_Levels;
