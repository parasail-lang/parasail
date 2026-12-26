--  Ada.Exceptions and Ada.Characters

with Report;
use Report;
with Ada.Exceptions;
use Ada.Exceptions;
with Ada.Characters.Handling;
use Ada.Characters.Handling;
with Ada.Characters.Latin_1;
procedure Occurrences is
   My : exception;
   package L renames Ada.Characters.Latin_1;
begin
   Comment (To_Upper ("abc") & To_Lower ('X') &
     Boolean'Image (Is_Digit ('3')) & L.Colon &
       Integer'Image (Character'Pos (L.LC_Y_Diaeresis)));
   begin
      raise My with "hi";
   exception
      when X : My =>
         Comment (Exception_Name (X) & "/" & Exception_Message (X));
   end;
   begin
      raise My with "ho";
   exception
      when X : others =>
         Comment (Exception_Information (X));
   end;
   begin
      raise Constraint_Error;
   exception
      when X : others =>
         Comment (Exception_Name (X));
         if Exception_Identity (X) = Constraint_Error'Identity then
            Comment ("same");
         end if;
         if Exception_Identity (X) = My'Identity then
            Comment ("wrong");
         end if;
   end;
   begin
      Raise_Exception (My'Identity, "via id");
   exception
      when X : My =>
         Comment (Exception_Message (X));
   end;
   declare
      O : Exception_Occurrence;
   begin
      begin
         raise My with "saved";
      exception
         when X : others =>
            Save_Occurrence (O, X);
      end;
      Reraise_Occurrence (O);
   exception
      when X : My =>
         Comment (Exception_Message (X));
   end;
end Occurrences;
