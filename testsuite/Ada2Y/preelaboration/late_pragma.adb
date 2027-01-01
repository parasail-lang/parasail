--  A pragma at the end of a file, after a unit, was lost if the word separate
--  occurs somewhere in the file
package Late is
   B : constant Boolean := not True;
end Late;
pragma Preelaborate (Late);

with Late;
package Late_User with Preelaborate is
   X : Boolean := Late.B;
end Late_User;

with Late_User;
with Ada.Text_IO;
procedure Late_Pragma is
begin
   Ada.Text_IO.Put_Line (Late_User.X'Image);
end Late_Pragma;

procedure Last;
pragma Preelaborate (Last);
