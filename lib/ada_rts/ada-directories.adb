with Host_IO; use Host_IO;
package body Ada.Directories is

   function Call_Host (Op : Integer; Name, Other, Form : String := "")
     return String
   is
      Result : constant String := Text_Of
        (Host_Directory_Text
           (Op, Standard."to_univ" (Name), Standard."to_univ" (Other),
            Standard."to_univ" (Form)));
      subtype Starting_At_1 is String (1 .. Result'Length);
   begin
      return Starting_At_1 (Result);
   end Call_Host;

   procedure Do_Command (Op : Integer; Name, Other, Form : String := "") is
      Result : constant String := Call_Host (Op, Name, Other, Form);
   begin
      null;
   end Do_Command;

   function Position (Digit : String) return Natural is
     (Character'Pos (Digit (Digit'First)) - Character'Pos ('0'));

   --  Directory and file operations

   function Current_Directory return String is
     (Call_Host (Dir_Current_Directory));

   procedure Set_Directory (Directory : String) is
   begin
      Do_Command (Dir_Set_Directory, Directory);
   end Set_Directory;

   procedure Create_Directory (New_Directory : String; Form : String := "") is
   begin
      Do_Command (Dir_Create_Directory, New_Directory, Form => Form);
   end Create_Directory;

   procedure Delete_Directory (Directory : String) is
   begin
      Do_Command (Dir_Delete_Directory, Directory);
   end Delete_Directory;

   procedure Create_Path (New_Directory : String; Form : String := "") is
   begin
      Do_Command (Dir_Create_Path, New_Directory, Form => Form);
   end Create_Path;

   procedure Delete_Tree (Directory : String) is
   begin
      Do_Command (Dir_Delete_Tree, Directory);
   end Delete_Tree;

   procedure Delete_File (Name : String) is
   begin
      Do_Command (Dir_Delete_File, Name);
   end Delete_File;

   procedure Rename (Old_Name, New_Name : String) is
   begin
      Do_Command (Dir_Rename, Old_Name, New_Name);
   end Rename;

   procedure Copy_File
     (Source_Name, Target_Name : String; Form : String := "") is
   begin
      Do_Command (Dir_Copy_File, Source_Name, Target_Name, Form);
   end Copy_File;

   --  File and directory name operations

   function Full_Name (Name : String) return String is
     (Call_Host (Dir_Full_Name, Name));

   function Simple_Name (Name : String) return String is
     (Call_Host (Dir_Simple_Name, Name));

   function Containing_Directory (Name : String) return String is
     (Call_Host (Dir_Containing_Directory, Name));

   function Extension (Name : String) return String is
     (Call_Host (Dir_Extension, Name));

   function Base_Name (Name : String) return String is
     (Call_Host (Dir_Base_Name, Name));

   function Compose
     (Containing_Directory : String := "";
      Name                 : String;
      Extension            : String := "") return String is
   begin
      if Name = "" then
         --  GNAT 16 does not detect this if there is an extension
         raise Name_Error with "the name is a null string";
      end if;
      return Call_Host (Dir_Compose, Containing_Directory, Name, Extension);
   end Compose;

   function Name_Case_Equivalence (Name : String) return Name_Case_Kind is
     (Name_Case_Kind'Val
        (Position (Call_Host (Dir_Name_Case_Equivalence, Name))));

   --  File and directory queries

   function Exists (Name : String) return Boolean is
     (Is_True (Dir_Exists, Name));

   function Kind (Name : String) return File_Kind is
     (File_Kind'Val (Position (Call_Host (Dir_Kind, Name))));

   function Size (Name : String) return File_Size is
     (File_Size'Value (Call_Host (Dir_Size, Name)));

   function Modification_Time (Name : String) return Ada.Calendar.Time is
     (Ada.Calendar.Time_Of_Nanos
        (Integer'Value (Call_Host (Dir_Modification_Time, Name))));

   --  Directory searching

   procedure Start_Search
     (Search    : in out Search_Type;
      Directory : String;
      Pattern   : String;
      Filter    : Filter_Type := (others => True))
   is
      Kinds : constant String (1 .. 3) :=
        (1 => (if Filter (File_Kind'Val (0)) then '1' else '0'),
         2 => (if Filter (Ordinary_File) then '1' else '0'),
         3 => (if Filter (Special_File) then '1' else '0'));
   begin
      End_Search (Search);
      Search.Entries := Unb.To_Unbounded_String
        (Call_Host (Dir_Search, Directory, Pattern, Kinds));
   end Start_Search;

   procedure End_Search (Search : in out Search_Type) is
   begin
      Search.Entries := Unb.Null_Unbounded_String;
      Search.Next := 1;
   end End_Search;

   function More_Entries (Search : Search_Type) return Boolean is
     (Search.Next <= Unb.Length (Search.Entries));

   procedure Get_Next_Entry
     (Search          : in out Search_Type;
      Directory_Entry : out Directory_Entry_Type)
   is
      function Next_Part return String is
      --  Return the text up to the next null character
         First : constant Positive := Search.Next;
         Last  : Natural := First - 1;
      begin
         while Unb.Element (Search.Entries, Last + 1) /= Character'Val (0) loop
            Last := Last + 1;
         end loop;
         Search.Next := Last + 2;
         return Unb.Slice (Search.Entries, First, Last);
      end Next_Part;
   begin
      if not More_Entries (Search) then
         raise Status_Error with "there are no more entries";
      end if;
      Directory_Entry.Kind := File_Kind'Val (Position (Next_Part));
      Directory_Entry.Size := File_Size'Value (Next_Part);
      Directory_Entry.Time :=
        Ada.Calendar.Time_Of_Nanos (Integer'Value (Next_Part));
      Directory_Entry.Simple := Unb.To_Unbounded_String (Next_Part);
      Directory_Entry.Full := Unb.To_Unbounded_String (Next_Part);
      Directory_Entry.Is_Valid := True;
   end Get_Next_Entry;

   procedure Search
     (Directory : String;
      Pattern   : String;
      Filter    : Filter_Type := (others => True);
      Process   : not null access procedure
        (Directory_Entry : Directory_Entry_Type))
   is
      Items : Search_Type;
      Item  : Directory_Entry_Type;
   begin
      Start_Search (Items, Directory, Pattern, Filter);
      while More_Entries (Items) loop
         Get_Next_Entry (Items, Item);
         Process (Item);
      end loop;
   end Search;

   --  Operations on directory entries

   procedure Check_Valid (Directory_Entry : Directory_Entry_Type) is
   begin
      if not Directory_Entry.Is_Valid then
         raise Status_Error with "the directory entry is invalid";
      end if;
   end Check_Valid;

   function Simple_Name (Directory_Entry : Directory_Entry_Type)
     return String is
   begin
      Check_Valid (Directory_Entry);
      return Unb.To_String (Directory_Entry.Simple);
   end Simple_Name;

   function Full_Name (Directory_Entry : Directory_Entry_Type)
     return String is
   begin
      Check_Valid (Directory_Entry);
      return Unb.To_String (Directory_Entry.Full);
   end Full_Name;

   function Kind (Directory_Entry : Directory_Entry_Type)
     return File_Kind is
   begin
      Check_Valid (Directory_Entry);
      return Directory_Entry.Kind;
   end Kind;

   function Size (Directory_Entry : Directory_Entry_Type)
     return File_Size is
   begin
      Check_Valid (Directory_Entry);
      return Directory_Entry.Size;
   end Size;

   function Modification_Time (Directory_Entry : Directory_Entry_Type)
     return Ada.Calendar.Time is
   begin
      Check_Valid (Directory_Entry);
      return Directory_Entry.Time;
   end Modification_Time;

end Ada.Directories;
