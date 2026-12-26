--  Functions with a class-wide result

with Ada.Text_IO; use Ada.Text_IO;
procedure Class_Results is
   package P is
      type T is tagged record V : Integer := 1; end record;
      function H (I : Integer) return T'Class;
      function G (X : T) return T'Class;
      type U is new T with record W : Integer := 2; end record;
      function F return U;
      function G (X : U) return T'Class;
      type T_Ptr is access all T'Class;
   end P;
   package body P is
      function F return U is (V => 5, W => 6);
      function H (I : Integer) return T'Class is (U'(V => I, W => I));
      function G (X : T) return T'Class is (X);
      function G (X : U) return T'Class is (U'(X.V, 9));
   end P;
   X : aliased P.U;
   Y : access P.U := new P.U'(V => 3, W => 4);
begin
   Put_Line (P.G (P.H (7)).V'Image);
   P.T'Class (Y.all) := P.T'Class (P.U'(P.F));
   Put_Line (Y.V'Image);
end Class_Results;
