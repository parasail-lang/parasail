--  Ada.Directories.Hierarchical_File_Names (RM A.16.1)

package Ada.Directories.Hierarchical_File_Names
  with Nonblocking, Global => in out synchronized
is

   function Is_Simple_Name (Name : String) return Boolean;
   function Is_Root_Directory_Name (Name : String) return Boolean;
   function Is_Parent_Directory_Name (Name : String) return Boolean;
   function Is_Current_Directory_Name (Name : String) return Boolean;
   function Is_Full_Name (Name : String) return Boolean;
   function Is_Relative_Name (Name : String) return Boolean;

   function Simple_Name (Name : String) return String
     renames Ada.Directories.Simple_Name;
   function Containing_Directory (Name : String) return String
     renames Ada.Directories.Containing_Directory;

   function Initial_Directory (Name : String) return String;
   function Relative_Name (Name : String) return String;

   function Compose
     (Directory     : String := "";
      Relative_Name : String;
      Extension     : String := "") return String;

end Ada.Directories.Hierarchical_File_Names;
