with Ada.Text_IO; use Ada.Text_IO;
procedure Class_Access is
   package Q is
      type Base is tagged record N : Integer := 1; end record;
      procedure Print (B : Base);
      type Kid is new Base with record M : Integer := 2; end record;
      overriding procedure Print (B : Kid);
      type Ptr is access all Base'Class;
      type Kid_Ptr is access all Kid;
   end Q;
   package body Q is
      procedure Print (B : Base) is
      begin
         Put_Line ("Base" & B.N'Image);
      end Print;
      procedure Print (B : Kid) is
      begin
         Put_Line ("Kid" & B.N'Image & B.M'Image);
      end Print;
   end Q;
   use Q;
   K : aliased Kid := (3, 4);
   A : Ptr := K'Access;
   B : aliased Base;
   C : Kid_Ptr := new Kid'(7, 8);
   D : Ptr := Ptr (C);
   procedure Show (X : access Base'Class) is
   begin
      X.Print;
      X.N := X.N + 1;
   end Show;
begin
   A.Print; K := (5, 6); A.Print; A.N := 9; K.Print;
   D.Print; C.all := (1, 1); D.Print; D.N := 2; C.Print;
   Put_Line (Boolean'Image (D = Ptr (C)) & Boolean'Image (A = D)
     & Boolean'Image (A = K'Access));
   Show (K'Access); Show (C); Show (D); C.Print;
   C := Kid_Ptr (A); C.Print; C.M := 77; K.Print;
   D := new Kid'(20, 21); C := Kid_Ptr (D); C.N := 30; D.Print;
   Put_Line (Boolean'Image (D = Ptr (C)));
   A := B'Access;
   begin
      C := Kid_Ptr (A); Put_Line ("wrong");
   exception
      when Constraint_Error => Put_Line ("tag check");
   end;
end Class_Access;
