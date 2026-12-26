with Ada.Text_IO; use Ada.Text_IO;
procedure Double_Dispatch is
   package P is
      type A is tagged record V : Integer := 0; end record;
      procedure Two (L, R : A);
      function Sum (L : Integer; M, R : A) return Integer;
      type B is new A with record Z : Integer := 0; end record;
      procedure Two (L, R : B);
      function Sum (L : Integer; M, R : B) return Integer;
   end P;
   package body P is
      procedure Two (L, R : A) is
      begin Put_Line ("A" & Integer'Image (L.V) & Integer'Image (R.V));
      end Two;
      procedure Two (L, R : B) is
      begin Put_Line ("B" & Integer'Image (L.Z) & Integer'Image (R.Z));
      end Two;
      function Sum (L : Integer; M, R : A) return Integer is (L + M.V + R.V);
      function Sum (L : Integer; M, R : B) return Integer is (L + M.Z * R.Z);
   end P;
   use P;
   procedure Do_It (L, R : A'Class) is
   begin
      Two (L, R);
      L.Two (R);
      Put_Line (Integer'Image (Sum (1, L, R)));
   end Do_It;
   A1, A2 : A; B1, B2 : B;
begin
   A1.V := 1; A2.V := 2; B1.Z := 11; B2.Z := 12;
   Do_It (A1, A2);
   Do_It (B1, B2);
   Do_It (B1, A2);
exception
   when Constraint_Error => Put_Line ("tag check");
end Double_Dispatch;
