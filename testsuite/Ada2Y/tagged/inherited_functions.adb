with Ada.Text_IO; use Ada.Text_IO;
procedure Inherited_Functions is
   --  Functions without parameters that derived types inherit
   package P is
      type T is tagged private;
      function Init return T;
      function Val (X : T) return Integer;
      type U is private;
      function Init_U return U;
      function Val (X : U) return Integer;
   private
      type T is tagged record N : Integer := 0; end record;
      function Init return T is ((N => 5));
      function Val (X : T) return Integer is (X.N);
      type U is new Integer;
      function Init_U return U is (6);
      function Val (X : U) return Integer is (Integer (X));
   end P;
   package Q is
      type E is new P.T with null record;
      type V is new P.U;
   end Q;
   B : Q.E := Q.Init;
   C : Q.V := Q.Init_U;
begin
   Put_Line (Q.Val (B)'Image & Q.Val (C)'Image);
   declare
      use Q;
      Y : E := Init;
      Z : V := Init_U;
   begin
      Put_Line (Val (Y)'Image & Val (Z)'Image);
   end;
end Inherited_Functions;
