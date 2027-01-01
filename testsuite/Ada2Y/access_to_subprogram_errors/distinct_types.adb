--  Values of another access-to-subprogram type, with the same profile

procedure Distinct_Types is

   type First is access function (X : Integer) return Integer;
   type Second is access function (X : Integer) return Integer;
   type Derived is new First;

   type Rec is record
      F : First;
   end record;

   type Table is array (1 .. 2) of First;

   function Twice (X : Integer) return Integer is (2 * X);

   procedure P (F : First) is null;
   procedure Q (F : First) is null;
   procedure Q (F : Second) is null;
   function G return First is (Twice'Access);

   A : First := Twice'Access;
   B : Second := Twice'Access;
   D : Derived := Twice'Access;
   R : Rec := (F => A);
   T : Table := (others => A);

   C : First := B;             --  ERROR: a value of another type
   E : constant Second := A;   --  ERROR: a value of another type

   function H return Second is (A);   --  ERROR: a value of another type

begin
   A := First (B);
   A := First (D);
   P (A);
   Q (B);
   A := B;                     --  ERROR: a value of another type
   A := D;                     --  ERROR: a derived type is another type
   D := A;                     --  ERROR: a value of the parent type
   B := G;                     --  ERROR: the result is of another type
   P (B);                      --  ERROR: a value of another type
   Q (Twice'Access);           --  ERROR: ambiguous
   R.F := B;                   --  ERROR: a value of another type
   R := (F => B);              --  ERROR: a value of another type
   T (1) := B;                 --  ERROR: a value of another type
   if A = B then               --  ERROR: no such "="
      null;
   end if;
   A := (if A = null then B else A);   --  ERROR: a value of another type
end Distinct_Types;
