with Ada.Text_IO;
package body Dups is
   procedure Finalize (X : in out N) is
   begin
      Ada.Text_IO.Put_Line ("finalize" & X.D'Image);
   end Finalize;
end Dups;
