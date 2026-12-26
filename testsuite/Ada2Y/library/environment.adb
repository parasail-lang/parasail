--  Ada.Environment_Variables
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Environment_Variables; use Ada.Environment_Variables;
procedure Environment is
   Name  : constant String := "ADA2Y_TEST";
   Count : Natural := 0;

   procedure Look (Name, Value : String) is
   begin
      if Name = Environment.Name then
         Count := Count + 1;
         Put_Line (Value);
      end if;
   end Look;
begin
   Clear (Name);
   Put_Line (Boolean'Image (Exists (Name)) & " " & Value (Name, "none"));
   begin
      Put_Line (Value (Name));
   exception
      when Constraint_Error => Put_Line ("Constraint_Error");
   end;
   Set (Name, "a=b, c");
   Put_Line (Value (Name));
   Iterate (Look'Access);
   Put_Line (Integer'Image (Count));
   Set (Name, "");
   Put_Line (Boolean'Image (Exists (Name)) & Value (Name)'Length'Image);
   Clear (Name);
   Put_Line (Boolean'Image (Exists (Name)));
end Environment;
