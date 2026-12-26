--  A name that needs a prefix or a use clause

with Ada.Text_IO;
with Ada.Strings.Unbounded;
procedure Not_Used is
   S : Unbounded_String;
begin
   Put_Line ("x");
   Put_Line ("again: this one is not reported");
end Not_Used;
