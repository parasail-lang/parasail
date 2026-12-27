with Ada.Text_IO; use Ada.Text_IO;
procedure Implicit_Bodies is
   package Q is
      type T is tagged record A : Integer := 1; end record;
      subtype S is Integer range 1 .. 3;
      procedure N (X : T; Y : S) is null;
      function F (X : T; Y : S) return Integer is (X.A + Y);
      generic type G is range <>; package Gen is
         subtype Pos is G range 1 .. G'Last;
         function H (Z : Pos; W : String) return String is (Z'Image & W);
         function "+" (Z : Pos; W : Boolean) return G is (if W then Z else 1);
      end Gen;
   end Q;
   use Q;
   package I is new Gen (Integer); use I;
   V : T; type U is new T with null record; W : U;
   Z : Integer := 0;
begin
   N (V, 2); N (W, 3); Put_Line (F (V, 2)'Image & F (W, 3)'Image & H (4, "x") & Integer'Image (3 + True));
   begin W.N (Z); Put_Line ("bad"); exception when Constraint_Error => Put_Line ("CE"); end;
   begin Put_Line (W.F (Z)'Image); exception when Constraint_Error => Put_Line ("CE"); end;
   begin Put_Line (H (Z, "y")); exception when Constraint_Error => Put_Line ("CE"); end;
   begin Put_Line (Integer'Image (Z + True)); exception when Constraint_Error => Put_Line ("CE"); end;
end Implicit_Bodies;
