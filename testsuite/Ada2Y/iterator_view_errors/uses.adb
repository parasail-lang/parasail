--  What cannot be done with stable containers
with Ada.Containers.Vectors;
procedure Uses is
   package Lists is new Ada.Containers.Vectors (Positive, Integer);
   List   : aliased Lists.Vector := [1, 2];
   View   : Lists.Stable.Vector (List'Access);
   None   : Lists.Stable.Vector;                          --  ERROR: constraint
   Copied : Lists.Stable.Vector := Lists.Stable.Copy (List);
begin
   View.Append (3);                                       --  ERROR: no Append
   Lists.Stable.Clear (View);                             --  ERROR: no Clear
   Copied := View;                                        --  ERROR: limited
   List := View;                                          --  ERROR: type
   for Number of View loop
      Number := 3;
   end loop;
   for Position in View.Iterate loop
      List (Position) := 1;                               --  ERROR: cursor
   end loop;
end Uses;
