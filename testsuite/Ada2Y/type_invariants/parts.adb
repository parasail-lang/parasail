with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Parts is
   --  Parts of parameters and results, and what access values designate
   package P is
      type Even is private with Type_Invariant => Is_Even (Even);
      function Is_Even (X : Even) return Boolean;
      type Pair is record
         A : Integer;
         B : Even;
      end record;
      type List is array (Positive range <>) of Even;
      type Grid is array (1 .. 2, 1 .. 2) of Even;
      type Variant (Has : Boolean := False) is record
         case Has is
            when True => V : Even;
            when False => null;
         end case;
      end record;
      type Nested is record
         L : List (1 .. 2);
         P : Pair;
      end record;
      type Ref is access all Even;
      type Pair_Ref is access Pair;
      type Holder is record
         R : Ref;                    --  Not a part of the holder
      end record;
      type Kind is (Good, Bad);

      procedure Set (X : in out Pair; K : Kind);
      procedure Set (X : in out List; K : Kind);
      procedure Set (X : in out Grid; K : Kind);
      procedure Set (X : in out Variant; K : Kind);
      procedure Set (X : in out Nested; K : Kind);
      procedure Set (X : in out Holder; K : Kind);
      procedure Set_Ref (X : Ref; K : Kind);
      procedure Set_Pair (X : Pair_Ref; K : Kind);
      procedure Set_Anonymous (X : access Even; K : Kind);
      procedure Set_Not_Null (X : not null access Even; K : Kind);
      function Set_Function (X : Ref; K : Kind) return Integer;
      function Make_Pair (K : Kind) return Pair;
      function Make_List (K : Kind) return List;
      function Make_Ref (K : Kind) return Ref;
      function Make_Anonymous (K : Kind) return access Even;
   private
      type Even is record
         N : Integer := 0;
      end record;
      function Is_Even (X : Even) return Boolean is (X.N mod 2 = 0);
   end P;

   package body P is
      function Value (K : Kind) return Even is
        (N => (if K = Good then 2 else 3));
      procedure Set (X : in out Pair; K : Kind) is
      begin X.B := Value (K); end Set;
      procedure Set (X : in out List; K : Kind) is
      begin X (X'Last) := Value (K); end Set;
      procedure Set (X : in out Grid; K : Kind) is
      begin X (2, 1) := Value (K); end Set;
      procedure Set (X : in out Variant; K : Kind) is
      begin
         if X.Has then X.V := Value (K); end if;
      end Set;
      procedure Set (X : in out Nested; K : Kind) is
      begin X.L (1) := Value (K); end Set;
      procedure Set (X : in out Holder; K : Kind) is
      begin X.R := new Even'(Value (K)); end Set;
      procedure Set_Ref (X : Ref; K : Kind) is
      begin
         if X /= null then X.all := Value (K); end if;
      end Set_Ref;
      procedure Set_Pair (X : Pair_Ref; K : Kind) is
      begin X.B := Value (K); end Set_Pair;
      procedure Set_Anonymous (X : access Even; K : Kind) is
      begin
         if X /= null then X.all := Value (K); end if;
      end Set_Anonymous;
      procedure Set_Not_Null (X : not null access Even; K : Kind) is
      begin X.all := Value (K); end Set_Not_Null;
      function Set_Function (X : Ref; K : Kind) return Integer is
      begin
         X.all := Value (K);
         return 1;
      end Set_Function;
      function Make_Pair (K : Kind) return Pair is ((1, Value (K)));
      function Make_List (K : Kind) return List is
        ((Value (Good), Value (Good), Value (K)));
      function Make_Ref (K : Kind) return Ref is (new Even'(Value (K)));
      function Make_Anonymous (K : Kind) return access Even is
        (new Even'(Value (K)));
   end P;
   use P;

   generic
      with procedure Action (K : Kind);
   procedure Try (Name : String);
   procedure Try (Name : String) is
   begin
      for K in Kind loop
         begin
            Action (K);
            Put_Line (Name & ", " & K'Image & ": no exception");
         exception
            when Assertion_Error =>
               Put_Line (Name & ", " & K'Image & ": exception");
         end;
      end loop;
   end Try;

   procedure A1 (K : Kind) is X : Pair; begin Set (X, K); end A1;
   procedure A2 (K : Kind) is X : List (3 .. 5); begin Set (X, K); end A2;
   procedure A3 (K : Kind) is X : Grid; begin Set (X, K); end A3;
   procedure A4 (K : Kind) is X : Variant (True); begin Set (X, K); end A4;
   procedure A5 (K : Kind) is X : Variant (False); begin Set (X, K); end A5;
   procedure A6 (K : Kind) is X : Nested; begin Set (X, K); end A6;
   procedure A7 (K : Kind) is X : Holder; begin Set (X, K); end A7;
   procedure B1 (K : Kind) is X : Ref := new Even; begin Set_Ref (X, K); end B1;
   procedure B2 (K : Kind) is begin Set_Ref (null, K); end B2;
   procedure B3 (K : Kind) is
      X : Pair_Ref := new Pair;
   begin
      Set_Pair (X, K);
   end B3;
   procedure B4 (K : Kind) is
      X : aliased Even;
   begin
      Set_Anonymous (X'Access, K);
   end B4;
   procedure B5 (K : Kind) is begin Set_Anonymous (null, K); end B5;
   procedure B6 (K : Kind) is
      X : aliased Even;
   begin
      Set_Not_Null (X'Access, K);
   end B6;
   procedure B7 (K : Kind) is
      X : Ref := new Even;
      N : Integer := Set_Function (X, K);
   begin
      null;
   end B7;
   procedure C1 (K : Kind) is X : Pair := Make_Pair (K); begin null; end C1;
   procedure C2 (K : Kind) is X : List := Make_List (K); begin null; end C2;
   procedure C3 (K : Kind) is X : Ref := Make_Ref (K); begin null; end C3;
   procedure C4 (K : Kind) is
      X : access Even := Make_Anonymous (K);
   begin
      null;
   end C4;
   procedure T1 is new Try (A1);
   procedure T2 is new Try (A2);
   procedure T3 is new Try (A3);
   procedure T4 is new Try (A4);
   procedure T5 is new Try (A5);
   procedure T6 is new Try (A6);
   procedure T7 is new Try (A7);
   procedure U1 is new Try (B1);
   procedure U2 is new Try (B2);
   procedure U3 is new Try (B3);
   procedure U4 is new Try (B4);
   procedure U5 is new Try (B5);
   procedure U6 is new Try (B6);
   procedure U7 is new Try (B7);
   procedure V1 is new Try (C1);
   procedure V2 is new Try (C2);
   procedure V3 is new Try (C3);
   procedure V4 is new Try (C4);
begin
   T1 ("component");
   T2 ("element");
   T3 ("element of a matrix");
   T4 ("component of a variant");
   T5 ("component that isn't there");
   T6 ("nested parts");
   T7 ("access component");
   U1 ("designated object");
   U2 ("null");
   U3 ("part of the designated object");
   U4 ("anonymous access");
   U5 ("anonymous null");
   U6 ("not null access");
   U7 ("access parameter of a function");
   V1 ("part of the result");
   V2 ("element of the result");
   V3 ("access result");
   V4 ("anonymous access result");
end Parts;
