--  Exceptions raised by Ada.Text_IO

with Ada.Text_IO;
use Ada.Text_IO;
with Ada.Exceptions;
use Ada.Exceptions;
procedure File_Errors is
   package IO is new Integer_IO (Integer);
   use IO;
   type FX is delta 0.5 range -10.0 .. 10.0;
   package FIO is new Fixed_IO (FX);
   use FIO;
   F : File_Type;
   I : Integer;
   X : FX := 1.5;
   procedure Show (E : Exception_Occurrence) is
   begin
      Put_Line (Exception_Name (E) & " " & Exception_Message (E));
   end Show;
begin
   begin
      Get (Standard_Output, I);
   exception
      when E : others =>
         Show (E);
   end;
   begin
      Get (F, I);
   exception
      when E : others =>
         Show (E);
   end;
   begin
      Put (Standard_Input, X);
   exception
      when E : others =>
         Show (E);
   end;
   begin
      Put (Standard_Input, X, Aft => 1);
   exception
      when Mode_Error =>
         Put_Line ("mode");
      when E : others =>
         Show (E);
   end;
   Create (F, Name => "File_Errors.tmp");
   Put (F, X);
   Put (F, " 2.5");
   Close (F);
   Open (F, In_File, "File_Errors.tmp");
   Get (F, X);
   Put (X);
   Get (F, X);
   Put (X);
   New_Line;
   begin
      Get (F, X);
   exception
      when E : others =>
         Show (E);
   end;
   Delete (F);
   if Is_Open (Standard_Input) then
      Put_Line ("open");
   end if;
end File_Errors;
