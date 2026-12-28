--  A main program that has the name Main ends with an exception
with Ada.Text_IO; use Ada.Text_IO;
with Objs;
procedure Main is
   Values : array (1 .. 3) of Integer := (others => 1);
   Index  : Integer := 4;
begin
   Put_Line ("main");
   Values (Index) := 2;
end Main;
