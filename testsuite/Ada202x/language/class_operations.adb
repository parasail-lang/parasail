--  Class-wide operations of private types

with Ada.Text_IO; use Ada.Text_IO;
procedure Class_Operations is
   package A is
      type T is tagged private;
      procedure CW (O : in out T'Class; N : Integer);
      procedure P (O : in out T);
      function Mk (N : Integer) return T;
   private
      type T is tagged record X : Integer := 1; end record;
   end A;
   package body A is
      procedure CW (O : in out T'Class; N : Integer) is begin O.X := O.X + N; O.P; end CW;
      procedure P (O : in out T) is begin Put_Line ("A.P" & O.X'Image); end P;
      function Mk (N : Integer) return T is (X => N);
   end A;
   package B is
      type U is new A.T with private;
      overriding procedure P (O : in out U);
      procedure Set (O : in out U; Y : Integer);
      overriding function Mk (N : Integer) return U;
   private
      type U is new A.T with record Y : Integer := 2; end record;
   end B;
   package body B is
      procedure P (O : in out U) is begin Put_Line ("B.P" & O.Y'Image); end P;
      procedure Set (O : in out U; Y : Integer) is begin O.Y := Y; end Set;
      function Mk (N : Integer) return U is (A.Mk (N) with Y => N);
   end B;
   use type A.T, B.U;
   X, X2 : B.U; W, W2 : A.T;
   C, D : A.T'Class := X;
begin
   Put_Line (Boolean'Image (X = X2) & Boolean'Image (W = W2));
   X.CW (4); W.CW (N => 7);
   Put_Line (Boolean'Image (X = X2) & Boolean'Image (W = W2) & Boolean'Image (C = D));
   X2.CW (4); Put_Line (Boolean'Image (X = X2));
   X.Set (9); Put_Line (Boolean'Image (X = X2));
   C.CW (3); Put_Line (Boolean'Image (C = D) & Boolean'Image (B.Mk (5) = B.Mk (5)));
end Class_Operations;
