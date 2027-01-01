--  Ada.Streams.Stream_IO (RM A.12.1)

with Ada.IO_Exceptions;
package Ada.Streams.Stream_IO
  with Preelaborate, Global => in out synchronized
is

   type Stream_Access is access all Root_Stream_Type'Class;

   type File_Type is limited private;

   type File_Mode is (In_File, Out_File, Append_File);

   type Count is range 0 .. 2 ** 62 - 1;
   subtype Positive_Count is Count range 1 .. Count'Last;
   --  Index into file, in stream elements

   procedure Create
     (File : in out File_Type;
      Mode : in File_Mode := Out_File;
      Name : in String := "";
      Form : in String := "");

   procedure Open
     (File : in out File_Type;
      Mode : in File_Mode;
      Name : in String;
      Form : in String := "");

   procedure Close  (File : in out File_Type);
   procedure Delete (File : in out File_Type);
   procedure Reset  (File : in out File_Type; Mode : in File_Mode);
   procedure Reset  (File : in out File_Type);

   function Mode (File : in File_Type) return File_Mode;
   function Name (File : in File_Type) return String;
   function Form (File : in File_Type) return String;

   function Is_Open (File : in File_Type) return Boolean;
   function End_Of_File (File : in File_Type) return Boolean;

   function Stream (File : in File_Type) return Stream_Access;
   --  Return stream access for use with T'Input and T'Output

   --  Read array of stream elements from file
   procedure Read
     (File : in File_Type;
      Item : out Stream_Element_Array;
      Last : out Stream_Element_Offset;
      From : in Positive_Count)
     with Global => overriding in out File;
   procedure Read
     (File : in File_Type;
      Item : out Stream_Element_Array;
      Last : out Stream_Element_Offset)
     with Global => overriding in out File;

   --  Write array of stream elements into file
   procedure Write
     (File : in File_Type;
      Item : in Stream_Element_Array;
      To   : in Positive_Count)
     with Global => overriding in out File;
   procedure Write (File : in File_Type; Item : in Stream_Element_Array)
     with Global => overriding in out File;

   --  Operations on position within file
   procedure Set_Index (File : in File_Type; To : in Positive_Count)
     with Global => overriding in out File;
   function Index (File : in File_Type) return Positive_Count;
   function Size  (File : in File_Type) return Count;

   procedure Set_Mode (File : in out File_Type; Mode : in File_Mode);

   procedure Flush (File : in File_Type);

   Status_Error : exception renames IO_Exceptions.Status_Error;
   Mode_Error   : exception renames IO_Exceptions.Mode_Error;
   Name_Error   : exception renames IO_Exceptions.Name_Error;
   Use_Error    : exception renames IO_Exceptions.Use_Error;
   Device_Error : exception renames IO_Exceptions.Device_Error;
   End_Error    : exception renames IO_Exceptions.End_Error;
   Data_Error   : exception renames IO_Exceptions.Data_Error;

private
   type File_Stream is new Root_Stream_Type with record
      Number : Integer := 0;
      --  Known to the interpreter; zero before the file is first opened
   end record;

   overriding procedure Read
     (Stream : in out File_Stream;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);
   overriding procedure Write
     (Stream : in out File_Stream; Item : in Stream_Element_Array);
   overriding procedure A2X_Put_Bytes
     (Stream : in out File_Stream; Buffer, Count : Integer);
   overriding procedure A2X_Get_Bytes
     (Stream : in out File_Stream; Buffer, Count : Integer);

   type File_Type is limited record
      Number : Integer := 0;
      Self   : Stream_Access;
   end record;
end Ada.Streams.Stream_IO;
