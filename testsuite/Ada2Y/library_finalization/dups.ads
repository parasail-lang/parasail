with Ada.Finalization;
package Dups is
   type N (D : Integer) is
     new Ada.Finalization.Limited_Controlled with null record;
   procedure Finalize (X : in out N);
   A : N (4);
   B : N (5);
end Dups;
