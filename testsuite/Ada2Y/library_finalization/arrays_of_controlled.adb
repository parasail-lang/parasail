with Ada.Text_IO; use Ada.Text_IO;
package body Arrays_Of_Controlled is
   procedure Adjust (X : in out T) is
   begin
      Put_Line ("adjust" & X.Id'Image);
   end Adjust;

   procedure Finalize (X : in out T) is
   begin
      Put_Line ("finalize" & X.Id'Image);
   end Finalize;
end Arrays_Of_Controlled;
