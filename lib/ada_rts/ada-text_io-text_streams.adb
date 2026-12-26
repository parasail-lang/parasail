with Host_IO;
package body Ada.Text_IO.Text_Streams is

   package Host renames Host_IO;
   use type Streams.Stream_Element_Offset;

   function Read_Byte (File : Integer) return Integer
     with Import, External_Name => "#text_stream_read";
   --  Return -1000 at the end of the file
   function Write_Byte (File, Value : Integer) return Integer
     with Import, External_Name => "#text_stream_write";

   function Stream (File : in File_Type) return Stream_Access is
      Result : Stream_Access;
   begin
      if not Is_Open (File) then
         raise Status_Error;
      end if;
      Result := new Text_Stream;
      Text_Stream (Result.all).Number := File.Number;
      return Result;
   end Stream;

   overriding procedure Read
     (Stream : in out Text_Stream;
      Item   : out Streams.Stream_Element_Array;
      Last   : out Streams.Stream_Element_Offset)
   is
      Value : Integer;
   begin
      Last := Item'First - 1;
      while Last < Item'Last loop
         Value := Read_Byte (Stream.Number);
         exit when Value = -1000;
         Host.Check (Value);
         Last := Last + 1;
         Item (Last) := Streams.Stream_Element (Value);
      end loop;
   end Read;

   overriding procedure Write
     (Stream : in out Text_Stream; Item : in Streams.Stream_Element_Array) is
   begin
      for E of Item loop
         Host.Check (Write_Byte (Stream.Number, Integer (E)));
      end loop;
   end Write;

end Ada.Text_IO.Text_Streams;
