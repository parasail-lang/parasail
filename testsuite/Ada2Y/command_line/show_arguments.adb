--  The arguments of a program, its name and its exit status
with Ada.Command_Line; use Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Options;
procedure Show_Arguments is
begin
   Put_Line (Command_Name & Argument_Count'Image & Options.Count'Image);
   for I in 1 .. Argument_Count loop
      Put_Line (I'Image & " """ & Argument (I) & """"
        & Argument (I)'First'Image);
   end loop;
   begin
      Put_Line (Argument (Argument_Count + 1));
   exception
      when Constraint_Error => Put_Line ("Constraint_Error");
   end;
   if Argument_Count > 0 then
      Set_Exit_Status (if Argument (1) = "fail" then Failure else 7);
      if Argument (Argument_Count) = "raise" then
         raise Program_Error with "asked for";
      end if;
   end if;
end Show_Arguments;
