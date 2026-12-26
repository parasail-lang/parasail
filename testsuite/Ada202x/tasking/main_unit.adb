--  Subunits, each in its own file

with Ada.Text_IO; use Ada.Text_IO;
procedure Main_Unit is
   X : Integer := 1;
   procedure P (Y : in out Integer) is separate;
   package Q is
      function F return Integer;
      procedure G;
   end Q;
   package body Q is separate;
   task T is
      entry E;
   end T;
   task body T is separate;
begin
   P (X);
   Put_Line (X'Image & Q.F'Image);
   Q.G;
   T.E;
end Main_Unit;
