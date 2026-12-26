--  Ada.Streams.Stream_IO.  Sizes are compared with that of Integer, which
--  is not the same for all compilers.

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Streams.Stream_IO; use Ada.Streams;
procedure Stream_Files is
   package SIO renames Ada.Streams.Stream_IO;
   use type SIO.Count;
   F : SIO.File_Type; S : SIO.Stream_Access;
   type Rec is record A : Integer; B : String (1 .. 4); end record;
   Int_Size : constant Integer := Integer'Stream_Size / 8;
   R : Rec; Data : Stream_Element_Array (1 .. 6); Last : Stream_Element_Offset;
begin
   SIO.Create (F, SIO.Out_File, "stream_files.tmp");
   S := SIO.Stream (F);
   Rec'Write (S, (77, "abcd"));
   String'Write (S, "plain text");
   Put_Line (Boolean'Image (SIO.Index (F) = SIO.Positive_Count (Int_Size + 15))
     & Boolean'Image (SIO.Size (F) = SIO.Count (Int_Size + 14)) & " " & SIO.Mode (F)'Image);
   SIO.Reset (F, SIO.In_File);
   S := SIO.Stream (F);
   Rec'Read (S, R);
   Put_Line (R.A'Image & R.B);
   SIO.Read (F, Data, Last);
   for I in 1 .. Last loop Put (Character'Val (Data (I))); end loop; New_Line;
   SIO.Read (F, Data, Last);
   Put_Line (Last'Image & SIO.End_Of_File (F)'Image);
   begin
      Integer'Read (S, R.A);
   exception
      when SIO.End_Error => Put_Line ("end error");
   end;
   SIO.Read (F, Data, Last, From => SIO.Positive_Count (Int_Size + 5));
   Put_Line (Character'Val (Data (1)) & "");
   begin
      SIO.Write (F, Data);
   exception
      when SIO.Mode_Error => Put_Line ("mode error");
   end;
   SIO.Delete (F);
   Put_Line (SIO.Is_Open (F)'Image);
end Stream_Files;
