--  A unit that does not exist, and one that is used without a with clause

with Ada.Text_IO;
with No_Such_Unit;                                  --  ERROR
use Text_IO; use Ada.Text_IO;                       --  ERROR
procedure Missing_Unit is
begin
   Put_Line ("not reached");
end Missing_Unit;
