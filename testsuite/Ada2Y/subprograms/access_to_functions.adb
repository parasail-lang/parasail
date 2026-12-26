--  Calls through access values, with and without .all

with Ada.Text_IO; use Ada.Text_IO;
procedure R3x is
   type Fn is access function (X : Integer) return Integer;
   function Sq (X : Integer) return Integer is (X * X);
   F : constant Fn := Sq'Access;
   T : constant array (1 .. 2) of Fn := (Sq'Access, Sq'Access);
begin
   Put_Line (F (3)'Image);
   Put_Line (F.all (3)'Image);
   Put_Line (T (1) (3)'Image);
   Put_Line (Integer'Image (T (1) (3)));
   for G of T loop Put_Line (Integer'Image (G (3))); end loop;
   for G of T loop Put_Line (Integer'Image (G.all (3))); end loop;
   for G of T loop Put_Line (G (3)'Image); end loop;
end R3x;
