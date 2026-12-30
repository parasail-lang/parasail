with Host_IO;
package body Ada.Command_Line is

   function Starting_At_1 (S : String) return String is
      subtype Result is String (1 .. S'Length);
   begin
      return Result (S);
   end Starting_At_1;

   function Argument_Count return Natural is (Host_IO.Argument_Count);

   function Argument (Number : Positive) return String is
   begin
      if Number > Argument_Count then
         raise Constraint_Error with
           "there is no argument number" & Number'Image;
      end if;
      return Starting_At_1 (Host_IO.Text_Of (Host_IO.Argument (Number)));
   end Argument;

   function Command_Name return String is
     (Starting_At_1 (Host_IO.Text_Of (Host_IO.Argument (0))));

   procedure Set_Exit_Status (Code : Exit_Status) is
   begin
      Host_IO.Set_Exit_Status (Integer (Code));
   end Set_Exit_Status;

end Ada.Command_Line;
