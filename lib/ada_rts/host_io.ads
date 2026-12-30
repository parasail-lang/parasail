--  Host_IO
--
--  Interface to the input and output of the host, for use in the bodies of
--  Ada.Text_IO and the other input-output packages.  It is not for use by
--  other programs.  See interpreter/psc-interpreter-host_io.adb.

package Host_IO is

   --  A function that returns an Integer returns a value that is not
   --  negative, or minus one of these.  A function that returns a string
   --  puts the character with the code of the status in front.
   Status_Err : constant := 1;
   Mode_Err   : constant := 2;
   Name_Err   : constant := 3;
   Use_Err    : constant := 4;
   Device_Err : constant := 5;
   End_Err    : constant := 6;
   Data_Err   : constant := 7;
   Layout_Err : constant := 8;

   procedure Check (Status : Integer; Message : String := "");
   --  Raise the exception for Status, if it is negative

   function Text_Of (Result : Univ_String) return String;
   --  Return what follows the status, or raise the exception it denotes

   subtype Univ_String is A2X.Core.Univ_String.Univ_String;
   subtype Univ_Real is A2X.Core.Univ_Real.Univ_Real;

   --  Kinds of number
   Signed      : constant := 0;
   Modular     : constant := 1;
   Real        : constant := 2;
   Enumeration : constant := 3;

   --  Operations on files
   Op_Is_Open          : constant := 0;
   Op_Mode             : constant := 1;
   Op_Close            : constant := 2;
   Op_Delete           : constant := 3;
   Op_Reset            : constant := 4;
   Op_Flush            : constant := 5;
   Op_Col              : constant := 6;
   Op_Line             : constant := 7;
   Op_Page             : constant := 8;
   Op_Line_Length      : constant := 9;
   Op_Page_Length      : constant := 10;
   Op_Set_Col          : constant := 11;
   Op_Set_Line         : constant := 12;
   Op_Set_Line_Length  : constant := 13;
   Op_Set_Page_Length  : constant := 14;
   Op_New_Line         : constant := 15;
   Op_New_Page         : constant := 16;
   Op_Skip_Line        : constant := 17;
   Op_Skip_Page        : constant := 18;
   Op_End_Of_Line      : constant := 19;
   Op_End_Of_Page      : constant := 20;
   Op_End_Of_File      : constant := 21;
   Op_Get              : constant := 22;
   Op_Look_Ahead       : constant := 23;
   Op_Get_Immediate    : constant := 24;
   Op_Get_If_Available : constant := 25;
   Op_Current_Input    : constant := 26;
   Op_Current_Output   : constant := 27;
   Op_Current_Error    : constant := 28;
   Op_Set_Input        : constant := 29;
   Op_Set_Output       : constant := 30;
   Op_Set_Error        : constant := 31;

   End_Of_Line_Code : constant := 256;

   --  Operations that read text
   Get_Line_Up_To : constant := 0;
   Get_Whole_Line : constant := 1;
   Get_Number     : constant := 2;
   Get_Name       : constant := 3;
   Get_Form       : constant := 4;

   function Open_File
     (Create, Mode : Integer; Name, Form : Univ_String) return Integer
     with Import, External_Name => "#host_open_file";

   function File_Operation (File, Op, Arg : Integer) return Integer
     with Import, External_Name => "#host_file_operation";

   function Put_Text
     (File : Integer; Item : Univ_String; How : Integer) return Integer
     with Import, External_Name => "#host_put_text";

   function Get_Text (File, Op, Kind, Arg : Integer) return Univ_String
     with Import, External_Name => "#host_get_text";

   function Scan_Number (Kind : Integer; From : Univ_String)
     return Univ_String
     with Import, External_Name => "#host_scan_number";

   function Integer_Image (Item, Kind, Base : Integer) return Univ_String
     with Import, External_Name => "#host_integer_image";

   function Real_Image (Item : Univ_Real; Fore, Aft, Exp : Integer)
     return Univ_String
     with Import, External_Name => "#host_real_image";

   --  Files of elements, for Ada.Sequential_IO and Ada.Direct_IO.  See
   --  interpreter/psc-interpreter-element_io.adb.

   Element_In     : constant := 0;
   Element_Inout  : constant := 1;
   Element_Out    : constant := 2;
   Element_Append : constant := 3;

   Elem_Op_Is_Open     : constant := 0;
   Elem_Op_Mode        : constant := 1;
   Elem_Op_Close       : constant := 2;
   Elem_Op_Delete      : constant := 3;
   Elem_Op_Reset       : constant := 4;
   Elem_Op_Flush       : constant := 5;
   Elem_Op_Index       : constant := 6;
   Elem_Op_Size        : constant := 7;
   Elem_Op_Set_Index   : constant := 8;
   Elem_Op_End_Of_File : constant := 9;
   Elem_Op_Advance     : constant := 10;

   function Open_Element_File
     (Create, Direct, Mode : Integer; Name, Form : Univ_String)
     return Integer
     with Import, External_Name => "#host_open_element_file";

   function Element_File_Operation (File, Op, Arg : Integer) return Integer
     with Import, External_Name => "#host_element_file_operation";

   function Element_File_Text (File, Which : Integer) return Univ_String
     with Import, External_Name => "#host_element_file_text";

   function UTC_Clock return Integer
     with Import, External_Name => "#host_utc_clock";
   --  UTC in nanoseconds since the start of 2150.  That way 64 bits are
   --  enough for the years 1901 to 2399.

   Unknown_Offset : constant := 99_999;

   function UTC_Offset (Nanos : Integer) return Integer
     with Import, External_Name => "#host_utc_offset";
   --  The number of minutes that the local time is ahead of UTC at a time
   --  given like that, or Unknown_Offset

   function Argument_Count return Integer
     with Import, External_Name => "#host_argument_count";

   function Argument (Number : Integer) return Univ_String
     with Import, External_Name => "#host_argument";
   --  Argument number 0 is the name of the program

   procedure Set_Exit_Status (Code : Integer)
     with Import, External_Name => "#set_exit_status";

   --  Operations on environment variables
   Env_Value     : constant := 0;
   Env_Set       : constant := 1;
   Env_Clear     : constant := 2;
   Env_Clear_All : constant := 3;
   Env_All       : constant := 4;

   function Host_Environment (Op : Integer; Name, Value : Univ_String)
     return Univ_String
     with Import, External_Name => "#host_environment";
   --  Return '0' if the variable doesn't exist or can't be set.  Otherwise
   --  return '1', followed by the value for Env_Value, or by Name=Value and a
   --  null character for each variable for Env_All.

   --  Operations on directories and file names
   Dir_Current_Directory : constant := 0;
   Dir_Set_Directory : constant := 1;
   Dir_Create_Directory : constant := 2;
   Dir_Delete_Directory : constant := 3;
   Dir_Create_Path : constant := 4;
   Dir_Delete_Tree : constant := 5;
   Dir_Delete_File : constant := 6;
   Dir_Rename : constant := 7;
   Dir_Copy_File : constant := 8;
   Dir_Full_Name : constant := 9;
   Dir_Simple_Name : constant := 10;
   Dir_Containing_Directory : constant := 11;
   Dir_Extension : constant := 12;
   Dir_Base_Name : constant := 13;
   Dir_Compose : constant := 14;
   Dir_Name_Case_Equivalence : constant := 15;
   Dir_Exists : constant := 16;
   Dir_Kind : constant := 17;
   Dir_Size : constant := 18;
   Dir_Modification_Time : constant := 19;
   Dir_Search : constant := 20;
   Dir_Is_Simple_Name : constant := 21;
   Dir_Is_Root_Directory_Name : constant := 22;
   Dir_Is_Parent_Directory_Name : constant := 23;
   Dir_Is_Current_Directory_Name : constant := 24;
   Dir_Is_Full_Name : constant := 25;
   Dir_Is_Relative_Name : constant := 26;
   Dir_Initial_Directory : constant := 27;
   Dir_Relative_Name : constant := 28;
   Dir_Compose_Relative : constant := 29;

   function Host_Directory_Text
     (Op : Integer; Name, Other, Form : Univ_String) return Univ_String
     with Import, External_Name => "#host_directory_text";
   --  See interpreter/psc-interpreter-host_io.adb

end Host_IO;
