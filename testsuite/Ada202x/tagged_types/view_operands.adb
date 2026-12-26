with Ada.Text_IO; use Ada.Text_IO;
procedure View_Operands is
   package P is
   type B is tagged record X : Integer := 1; end record;
   type K is new B with record Y : Integer := 2; end record;
   procedure Set (A : in out K; V, W : Integer);
   function Sum (A : K; V : Integer) return Integer is (A.X + A.Y + V);
   end P;
   package body P is
   procedure Set (A : in out K; V, W : Integer) is
   begin A.X := V;
      A.Y := W;
   end Set;
   end P;
   use P;
   procedure T (C : in out B'Class) is
   begin
      Set (K (C), 5, 6);
      Put_Line (Integer'Image (Sum (K (C), 100)) & Integer'Image (C.X));
      Set (K'Class (C), 7, 8);
      Put_Line (Integer'Image (Sum (K'Class (C), 100)) & Integer'Image (C.X));
   end T;
   O : K;
begin
   T (O); Put_Line (Integer'Image (O.X) & Integer'Image (O.Y));
end View_Operands;
