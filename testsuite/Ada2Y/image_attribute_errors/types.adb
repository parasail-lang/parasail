with Ada.Strings.Text_Buffers;
procedure Types is
   package Buffers renames Ada.Strings.Text_Buffers;

   type Good is null record;
   procedure Put_Good
     (Buffer : in out Buffers.Root_Buffer_Type'Class; Arg : Good) is null;

   type Bad is null record;
   for Bad'Put_Image use Put_Good;              -- parameter of another type

   type Text is null record;
   procedure Put_Text (Buffer : in out String; Arg : Text) is null;
   for Text'Put_Image use Put_Text;             -- not a buffer

   type Missing is null record
     with Put_Image => Put_Missing;             -- not declared
begin
   null;
end Types;
