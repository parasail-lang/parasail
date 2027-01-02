with Ada.Exceptions; use Ada.Exceptions;
with Ada.Text_IO; use Ada.Text_IO;
--  Exception_Occurrence and Exception_Id are definite types (11.4.1)
procedure Occurrences is
   Error : exception;

   type Log_Entry is record
      Number : Natural := 0;
      What   : Exception_Occurrence;
   end record;
   type Log is array (1 .. 2) of Log_Entry;

   generic
      type T is limited private;
   package Holder is
      Object : T;
   end Holder;
   package Occurrence_Holder is new Holder (Exception_Occurrence);

   Id   : Exception_Id;
   Last : Exception_Occurrence;
   Logs : Log;
begin
   for I in Logs'Range loop
      begin
         raise Error with "number" & I'Image;
      exception
         when E : Error =>
            Logs (I).Number := I;
            Save_Occurrence (Logs (I).What, E);
            Save_Occurrence (Last, E);
            Save_Occurrence (Occurrence_Holder.Object, E);
            Id := Exception_Identity (E);
      end;
   end loop;
   for E of Logs loop
      Put_Line (E.Number'Image & ": " & Exception_Message (E.What));
   end loop;
   Put_Line (Exception_Message (Occurrence_Holder.Object));
   Put_Line (Exception_Name (Id));
   Reraise_Occurrence (Last);
exception
   when E : Error => Put_Line ("again " & Exception_Message (E));
end Occurrences;
