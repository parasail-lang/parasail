with Ada.Text_IO; use Ada.Text_IO;
package body Objs is
   Hidden : Obj;

   procedure Finalize (X : in out Obj) is
   begin
      Put_Line ("finalize" & X.Id'Image);
      Count := Count + 1;
      if X.Id = 2 then
         Put_Line ("count" & Count'Image);
      end if;
   end Finalize;
begin
   First.Id := 1;
   Both.A.Id := 2;
   Both.B.Id := 3;
   Row (1).Id := 4;
   Row (2).Id := 5;
   Hidden.Id := 6;
end Objs;
