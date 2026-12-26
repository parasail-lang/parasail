--  Enumeration types: attributes, loops, overloaded literals, arrays

with Ada.Text_IO; use Ada.Text_IO;
procedure Enumerations is
   type Day is (Mon, Tue, Wed, Thu, Fri, Sat, Sun);
   subtype Weekday is Day range Mon .. Fri;
   type Star is (Sun, Moon, Mars);
   type Priority is (Low, Medium, High);
   for Priority use (Low => 1, Medium => 5, High => 10);

   type Hours is array (Day) of Natural;
   Work : Hours := (Weekday => 8, others => 0);
   Total : Natural := 0;
   Last_Day : Day := Sun;

   function Is_Free (D : Day) return Boolean is (D not in Weekday);
   function Name (S : Star) return String is (S'Image);
   function Name (D : Day) return String is ("day " & D'Image);

   package Day_IO is new Enumeration_IO (Day);
begin
   for D in Day loop
      Total := Total + Work (D);
      if Is_Free (D) then
         Put (D'Image & " ");
      end if;
   end loop;
   Put_Line (Total'Image);
   Put_Line (Name (Star'(Sun)) & ", " & Name (Day'(Sun)) & ", "
             & Name (Mars));
   Put_Line (Day'Image (Day'Succ (Tue)) & Day'Pos (Sat)'Image & " "
             & Day'Val (0)'Image & " " & Day'Value ("fri")'Image);
   Put_Line (Weekday'Last'Image & " " & Day'Last'Image);
   Put_Line (Boolean'Image (Mon < Wed) & " " & Day'Max (Thu, Tue)'Image);
   for P in reverse Priority loop
      Put (P'Image & Priority'Pos (P)'Image & " ");
   end loop;
   New_Line;
   Put_Line (Character'Pos ('a')'Image & Character'Val (66)
             & Character'Succ ('x') & " " & Character'Image ('z'));
   Day_IO.Put (Wed);
   Day_IO.Put (Thu, Width => 6, Set => Lower_Case);
   Put_Line ("|");
   begin
      Put_Line (Day'Succ (Last_Day)'Image);
   exception
      when Constraint_Error => Put_Line ("Sun has no successor");
   end;
   begin
      Put_Line (Day'Value ("Someday")'Image);
   exception
      when Constraint_Error => Put_Line ("no such day");
   end;
   case Day'(Tue) is
      when Mon | Wed .. Thu => Put_Line ("no");
      when Tue => Put_Line ("yes");
      when others => Put_Line ("no");
   end case;
end Enumerations;
