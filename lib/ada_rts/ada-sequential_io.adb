with Host_IO;
package body Ada.Sequential_IO is

   package Host renames Host_IO;

   type One_Element is array (1 .. 1) of Element_Type;
   Like : One_Element;
   --  This is used only to call the operations Write_Component_To_Host and
   --  Read_Component_From_Host, which are next to those of array types; see
   --  A2X.Core.Array_Types

   function Host_Mode (Mode : File_Mode) return Integer is
     (case Mode is
         when In_File     => Host.Element_In,
         when Out_File    => Host.Element_Out,
         when Append_File => Host.Element_Append);

   function Ada_Mode (Host_Mode : Integer) return File_Mode is
     (case Host_Mode is
         when Host.Element_In  => In_File,
         when Host.Element_Out => Out_File,
         when others           => Append_File);

   function Univ (S : String) return Host.Univ_String is
     (Standard."to_univ" (S));

   procedure Do_It (File : File_Type; Op : Integer; Arg : Integer := 0) is
   begin
      Host.Check (Host.Element_File_Operation (File.Number, Op, Arg));
   end Do_It;

   function Query (File : File_Type; Op : Integer) return Integer is
      Result : constant Integer :=
        Host.Element_File_Operation (File.Number, Op, 0);
   begin
      Host.Check (Result);
      return Result;
   end Query;

   --  File management

   procedure Open_Or_Create
     (File : in out File_Type; Create : Integer; Mode : File_Mode;
      Name, Form : String) is
      Number : Integer;
   begin
      if Is_Open (File) then
         raise Status_Error;
      end if;
      Number := Host.Open_Element_File
        (Create, 0, Host_Mode (Mode), Univ (Name), Univ (Form));
      Host.Check (Number);
      File.Number := Number;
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
      Do_It (File, Host.Elem_Op_Close);
      File.Number := 0;
   end Close;

   procedure Delete (File : in out File_Type) is
   begin
      Do_It (File, Host.Elem_Op_Delete);
      File.Number := 0;
   end Delete;

   procedure Reset (File : in out File_Type; Mode : in File_Mode) is
   begin
      Do_It (File, Host.Elem_Op_Reset, Host_Mode (Mode));
   end Reset;

   procedure Reset (File : in out File_Type) is
   begin
      Do_It (File, Host.Elem_Op_Reset, -1);
   end Reset;

   function Mode (File : in File_Type) return File_Mode is
     (Ada_Mode (Query (File, Host.Elem_Op_Mode)));

   function Name (File : in File_Type) return String is
     (Host.Text_Of (Host.Element_File_Text (File.Number, 0)));

   function Form (File : in File_Type) return String is
     (Host.Text_Of (Host.Element_File_Text (File.Number, 1)));

   function Is_Open (File : in File_Type) return Boolean is
     (File.Number /= 0 and then Query (File, Host.Elem_Op_Is_Open) = 1);

   procedure Flush (File : in File_Type) is
   begin
      Do_It (File, Host.Elem_Op_Flush);
   end Flush;

   --  Input and output operations

   procedure Read (File : in File_Type; Item : out Element_Type) is
      Index : constant Integer := Query (File, Host.Elem_Op_Advance);
   begin
      Item := Read_Component_From_Host (File.Number, Index, Like);
   exception
      when Constraint_Error => raise Data_Error;
   end Read;

   procedure Write (File : in File_Type; Item : in Element_Type) is
   begin
      Host.Check (Write_Component_To_Host (File.Number, Item, Like));
   end Write;

   function End_Of_File (File : in File_Type) return Boolean is
     (Query (File, Host.Elem_Op_End_Of_File) = 1);

end Ada.Sequential_IO;
