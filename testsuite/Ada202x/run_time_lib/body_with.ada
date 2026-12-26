package PP is
  procedure Do_It;
end PP;
with Ada.Calendar; use Ada.Calendar;
package body PP is
  procedure Do_It is M : Month_Number := 3; begin M := M + 1; end Do_It;
end PP;
