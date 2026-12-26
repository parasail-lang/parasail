with Ada.Text_IO; use Ada.Text_IO;
procedure Class_Equality is
   package P is
      type A is tagged record X : Integer := 1; end record;
      type B is new A with record Y : Integer := 2; end record;
   end P;
   use P;
   function Same (L, R : A'Class) return Boolean is (L = R);
   A1 : A; B1, B2, B3 : B;
begin
   B3.Y := 7;
   Put_Line (Same (A1, B1)'Image & Same (B1, B2)'Image & Same (B1, B3)'Image);
   Put_Line (Boolean'Image (A (B1) = A (B3)) & Boolean'Image (B1 = B3));
end Class_Equality;
