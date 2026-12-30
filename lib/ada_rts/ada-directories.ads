--  Ada.Directories (RM A.16)

with Ada.Calendar;
with Ada.IO_Exceptions;
private with Ada.Finalization;
private with Ada.Strings.Unbounded;
package Ada.Directories
  with Global => in out synchronized
is

   --  Directory and file operations

   function Current_Directory return String;
   procedure Set_Directory (Directory : String);
   procedure Create_Directory (New_Directory : String; Form : String := "");
   procedure Delete_Directory (Directory : String);
   procedure Create_Path (New_Directory : String; Form : String := "");
   procedure Delete_Tree (Directory : String);
   procedure Delete_File (Name : String);
   procedure Rename (Old_Name, New_Name : String);
   procedure Copy_File
     (Source_Name, Target_Name : String; Form : String := "");

   --  File and directory name operations

   function Full_Name (Name : String) return String
     with Nonblocking;
   function Simple_Name (Name : String) return String
     with Nonblocking;
   function Containing_Directory (Name : String) return String
     with Nonblocking;
   function Extension (Name : String) return String
     with Nonblocking;
   function Base_Name (Name : String) return String
     with Nonblocking;
   function Compose
     (Containing_Directory : String := "";
      Name                 : String;
      Extension            : String := "") return String
     with Nonblocking;

   type Name_Case_Kind is
     (Unknown, Case_Sensitive, Case_Insensitive, Case_Preserving);

   function Name_Case_Equivalence (Name : String) return Name_Case_Kind;

   --  File and directory queries

   type File_Kind is (Directory, Ordinary_File, Special_File);

   type File_Size is range 0 .. 2 ** 63 - 1;

   function Exists (Name : String) return Boolean;
   function Kind (Name : String) return File_Kind;
   function Size (Name : String) return File_Size;
   function Modification_Time (Name : String) return Ada.Calendar.Time;

   --  Directory searching

   type Directory_Entry_Type is limited private;

   type Filter_Type is array (File_Kind) of Boolean;

   type Search_Type is limited private;

   procedure Start_Search
     (Search    : in out Search_Type;
      Directory : String;
      Pattern   : String;
      Filter    : Filter_Type := (others => True));

   procedure End_Search (Search : in out Search_Type);

   function More_Entries (Search : Search_Type) return Boolean;

   procedure Get_Next_Entry
     (Search          : in out Search_Type;
      Directory_Entry : out Directory_Entry_Type);

   procedure Search
     (Directory : String;
      Pattern   : String;
      Filter    : Filter_Type := (others => True);
      Process   : not null access procedure
        (Directory_Entry : Directory_Entry_Type))
     with Allows_Exit;

   --  Operations on directory entries

   function Simple_Name (Directory_Entry : Directory_Entry_Type)
     return String;
   function Full_Name (Directory_Entry : Directory_Entry_Type)
     return String;
   function Kind (Directory_Entry : Directory_Entry_Type)
     return File_Kind;
   function Size (Directory_Entry : Directory_Entry_Type)
     return File_Size;
   function Modification_Time (Directory_Entry : Directory_Entry_Type)
     return Ada.Calendar.Time;

   Status_Error : exception renames Ada.IO_Exceptions.Status_Error;
   Name_Error   : exception renames Ada.IO_Exceptions.Name_Error;
   Use_Error    : exception renames Ada.IO_Exceptions.Use_Error;
   Device_Error : exception renames Ada.IO_Exceptions.Device_Error;

private

   package Unb renames Ada.Strings.Unbounded;

   type Directory_Entry_Type is limited record
      Is_Valid : Boolean := False;
      Kind     : File_Kind := Ordinary_File;
      Size     : File_Size := 0;
      Time     : Ada.Calendar.Time;
      Simple   : Unb.Unbounded_String;
      Full     : Unb.Unbounded_String;
   end record;

   type Search_Type is new Ada.Finalization.Limited_Controlled with record
      Entries : Unb.Unbounded_String;
      --  All entries, as returned by the host when the search was started

      Next    : Positive := 1;
      --  The index in Entries of the next one
   end record;

   function Call_Host (Op : Integer; Name, Other, Form : String := "")
     return String
     with Nonblocking;
   --  Also for the child Hierarchical_File_Names

   function Is_True (Op : Integer; Name : String) return Boolean is
     (Call_Host (Op, Name) = "1")
     with Nonblocking;

end Ada.Directories;
