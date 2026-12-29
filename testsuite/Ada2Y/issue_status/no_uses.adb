--  Nothing here depends on an Ada Issue, although the directory has a unit
--  that does
with Ada.Text_IO;
procedure No_Uses is
begin
   Ada.Text_IO.Put_Line ("nothing to report");
end No_Uses;
