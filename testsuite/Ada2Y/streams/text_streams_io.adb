--  Ada.Text_IO.Text_Streams

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Text_IO.Text_Streams; use Ada.Text_IO.Text_Streams;
procedure Text_Streams_IO is
   F : File_Type; S : Stream_Access; T : String (1 .. 5);
begin
   String'Write (Stream (Standard_Output), "to standard output" & ASCII.LF);
   Create (F, Out_File, "text_streams_io.tmp");
   Put (F, "Number: ");
   String'Write (Stream (F), "12345");
   New_Line (F);
   Reset (F, In_File);
   Put_Line (Get_Line (F));
   Reset (F, In_File);
   S := Stream (F);
   String'Read (S, T);
   Put_Line (T);
   Delete (F);
end Text_Streams_IO;
