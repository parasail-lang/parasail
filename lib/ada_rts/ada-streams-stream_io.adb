with Host_IO;
package body Ada.Streams.Stream_IO is

   package Host renames Host_IO;

   Max_Buffer : constant := 4096;
   --  As in interpreter/psc-interpreter-streams.adb

   Op_Is_Open     : constant := 0;
   Op_Mode        : constant := 1;
   Op_Close       : constant := 2;
   Op_Delete      : constant := 3;
   Op_Reset       : constant := 4;
   Op_Flush       : constant := 5;
   Op_Index       : constant := 6;
   Op_Size        : constant := 7;
   Op_Set_Index   : constant := 8;
   Op_End_Of_File : constant := 9;
   Op_Set_Mode    : constant := 10;
   Op_Buffer      : constant := 11;

   function Open_Stream_File
     (Create, Mode : Integer; Name, Form : Host.Univ_String) return Integer
     with Import, External_Name => "#stream_open_file";
   function Stream_File_Operation (File, Op, Arg : Integer) return Integer
     with Import, External_Name => "#stream_file_operation";
   function Stream_File_Text (File, Which : Integer) return Host.Univ_String
     with Import, External_Name => "#stream_file_text";
   function Read_Stream_File (File, Buffer, Count : Integer) return Integer
     with Import, External_Name => "#stream_file_read";
   --  Return the number of bytes that were read
   function Write_Stream_File (File, Buffer, Count : Integer) return Integer
     with Import, External_Name => "#stream_file_write";
   function Get_Byte (Buffer, Index : Integer) return Integer
     with Import, External_Name => "#stream_get_byte";
   procedure Put_Byte (Buffer, Index, Value : Integer)
     with Import, External_Name => "#stream_put_byte";

   function Univ (S : String) return Host.Univ_String is
     (Standard."to_univ" (S));

   function Query (Number, Op : Integer; Arg : Integer := 0) return Integer is
      Result : constant Integer := Stream_File_Operation (Number, Op, Arg);
   begin
      Host.Check (Result);
      return Result;
   end Query;

   procedure Do_It (Number, Op : Integer; Arg : Integer := 0) is
   begin
      Host.Check (Stream_File_Operation (Number, Op, Arg));
   end Do_It;

   procedure Open_Or_Create
     (File : in out File_Type; Create : Integer; Mode : File_Mode;
      Name, Form : String) is
      Number : Integer;
   begin
      if Is_Open (File) then
         raise Status_Error;
      end if;
      Number := Open_Stream_File
        (Create, File_Mode'Pos (Mode), Univ (Name), Univ (Form));
      Host.Check (Number);
      File.Number := Number;
      File.Self := new File_Stream;
      File_Stream (File.Self.all).Number := Number;
   end Open_Or_Create;

   procedure Create
     (File : in out File_Type;
      Mode : in File_Mode := Out_File;
      Name : in String := "";
      Form : in String := "") is
   begin
      Open_Or_Create (File, 1, Mode, Name, Form);
   end Create;

   procedure Open
     (File : in out File_Type;
      Mode : in File_Mode;
      Name : in String;
      Form : in String := "") is
   begin
      Open_Or_Create (File, 0, Mode, Name, Form);
   end Open;

   procedure Close (File : in out File_Type) is
   begin
      Do_It (File.Number, Op_Close);
      File.Number := 0;
   end Close;

   procedure Delete (File : in out File_Type) is
   begin
      Do_It (File.Number, Op_Delete);
      File.Number := 0;
   end Delete;

   procedure Reset (File : in out File_Type; Mode : in File_Mode) is
   begin
      Do_It (File.Number, Op_Reset, File_Mode'Pos (Mode));
   end Reset;

   procedure Reset (File : in out File_Type) is
   begin
      Do_It (File.Number, Op_Reset, -1);
   end Reset;

   function Mode (File : in File_Type) return File_Mode is
     (File_Mode'Val (Query (File.Number, Op_Mode)));

   function Name (File : in File_Type) return String is
     (Host.Text_Of (Stream_File_Text (File.Number, 0)));

   function Form (File : in File_Type) return String is
     (Host.Text_Of (Stream_File_Text (File.Number, 1)));

   function Is_Open (File : in File_Type) return Boolean is
     (File.Number /= 0 and then Query (File.Number, Op_Is_Open) = 1);

   function End_Of_File (File : in File_Type) return Boolean is
     (Query (File.Number, Op_End_Of_File) = 1);

   function Stream (File : in File_Type) return Stream_Access is
   begin
      if not Is_Open (File) then
         raise Status_Error;
      end if;
      return File.Self;
   end Stream;

   procedure Read_Array
     (Number : Integer; Item : out Stream_Element_Array;
      Last : out Stream_Element_Offset)
   is
      Buffer : constant Integer := Query (Number, Op_Buffer);
      Wanted, Got : Integer;
   begin
      Last := Item'First - 1;
      loop
         Wanted := Integer'Min (Integer (Item'Last - Last), Max_Buffer);
         Got := Read_Stream_File (Number, Buffer, Wanted);
         Host.Check (Got);
         for I in 1 .. Got loop
            Item (Last + Stream_Element_Offset (I)) :=
              Stream_Element (Get_Byte (Buffer, I));
         end loop;
         Last := Last + Stream_Element_Offset (Got);
         exit when Got < Wanted or else Last >= Item'Last;
      end loop;
   end Read_Array;

   procedure Write_Array (Number : Integer; Item : in Stream_Element_Array) is
      Buffer : constant Integer := Query (Number, Op_Buffer);
      Used   : Integer := 0;
   begin
      for E of Item loop
         if Used = Max_Buffer then
            Host.Check (Write_Stream_File (Number, Buffer, Used));
            Used := 0;
         end if;
         Used := Used + 1;
         Put_Byte (Buffer, Used, Integer (E));
      end loop;
      Host.Check (Write_Stream_File (Number, Buffer, Used));
   end Write_Array;

   procedure Read
     (File : in File_Type;
      Item : out Stream_Element_Array;
      Last : out Stream_Element_Offset) is
   begin
      Read_Array (File.Number, Item, Last);
   end Read;

   procedure Read
     (File : in File_Type;
      Item : out Stream_Element_Array;
      Last : out Stream_Element_Offset;
      From : in Positive_Count) is
   begin
      Set_Index (File, From);
      Read_Array (File.Number, Item, Last);
   end Read;

   procedure Write (File : in File_Type; Item : in Stream_Element_Array) is
   begin
      Write_Array (File.Number, Item);
   end Write;

   procedure Write
     (File : in File_Type;
      Item : in Stream_Element_Array;
      To   : in Positive_Count) is
   begin
      Set_Index (File, To);
      Write_Array (File.Number, Item);
   end Write;

   procedure Set_Index (File : in File_Type; To : in Positive_Count) is
   begin
      Do_It (File.Number, Op_Set_Index, Integer (To));
   end Set_Index;

   function Index (File : in File_Type) return Positive_Count is
     (Positive_Count (Query (File.Number, Op_Index)));

   function Size (File : in File_Type) return Count is
     (Count (Query (File.Number, Op_Size)));

   procedure Set_Mode (File : in out File_Type; Mode : in File_Mode) is
   begin
      Do_It (File.Number, Op_Set_Mode, File_Mode'Pos (Mode));
   end Set_Mode;

   procedure Flush (File : in File_Type) is
   begin
      Do_It (File.Number, Op_Flush);
   end Flush;

   --  Operations of File_Stream

   overriding procedure Read
     (Stream : in out File_Stream;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset) is
   begin
      Read_Array (Stream.Number, Item, Last);
   end Read;

   overriding procedure Write
     (Stream : in out File_Stream; Item : in Stream_Element_Array) is
   begin
      Write_Array (Stream.Number, Item);
   end Write;

   overriding procedure A2X_Put_Bytes
     (Stream : in out File_Stream; Buffer, Count : Integer) is
   begin
      --  Avoid the array
      Host.Check (Write_Stream_File (Stream.Number, Buffer, Count));
   end A2X_Put_Bytes;

   overriding procedure A2X_Get_Bytes
     (Stream : in out File_Stream; Buffer, Count : Integer)
   is
      Got : constant Integer :=
        Read_Stream_File (Stream.Number, Buffer, Count);
   begin
      Host.Check (Got);
      if Got < Count then
         raise End_Error;
      end if;
   end A2X_Get_Bytes;

end Ada.Streams.Stream_IO;
