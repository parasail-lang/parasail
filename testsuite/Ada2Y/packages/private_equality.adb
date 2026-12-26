--  A record type completes the private type, so its "=" is used outside the
--  package as well, although it is declared in the private part
with Ada.Text_IO; use Ada.Text_IO; with Hidden_Equality;
procedure Private_Equality is
   use type Hidden_Equality.T;
   A : Hidden_Equality.T := Hidden_Equality.Make (1, 2); B : Hidden_Equality.T := Hidden_Equality.Make (1, 3);
begin
   Put_Line (Boolean'Image (A = B) & Boolean'Image (A /= B));
end Private_Equality;
