with Dups;
package body Fails is
   --  This raises Constraint_Error, and ends the program
begin
   X := 1 / (Dups.A.D - 4);
end Fails;
