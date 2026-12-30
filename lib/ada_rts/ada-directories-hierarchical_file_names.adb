with Host_IO; use Host_IO;
package body Ada.Directories.Hierarchical_File_Names is

   function Is_Simple_Name (Name : String) return Boolean is
     (Is_True (Dir_Is_Simple_Name, Name));

   function Is_Root_Directory_Name (Name : String) return Boolean is
     (Is_True (Dir_Is_Root_Directory_Name, Name));

   function Is_Parent_Directory_Name (Name : String) return Boolean is
     (Is_True (Dir_Is_Parent_Directory_Name, Name));

   function Is_Current_Directory_Name (Name : String) return Boolean is
     (Is_True (Dir_Is_Current_Directory_Name, Name));

   function Is_Full_Name (Name : String) return Boolean is
     (Is_True (Dir_Is_Full_Name, Name));

   function Is_Relative_Name (Name : String) return Boolean is
     (Is_True (Dir_Is_Relative_Name, Name));

   function Initial_Directory (Name : String) return String is
     (Call_Host (Dir_Initial_Directory, Name));

   function Relative_Name (Name : String) return String is
     (Call_Host (Dir_Relative_Name, Name));

   function Compose
     (Directory     : String := "";
      Relative_Name : String;
      Extension     : String := "") return String is
   begin
      if Extension = "" then
         return Call_Host (Dir_Compose_Relative, Directory, Relative_Name);
      elsif not Is_Relative_Name (Relative_Name) then
         raise Name_Error with "not a relative name: " & Relative_Name;
      end if;
      --  GNAT 16 omits the separator before the extension, so let the
      --  function for simple names add it.  It also checks the extension.
      return Call_Host
        (Dir_Compose_Relative,
         Directory,
         (if Is_Simple_Name (Relative_Name)
          then Ada.Directories.Compose ("", Relative_Name, Extension)
          else Ada.Directories.Compose
            (Containing_Directory (Relative_Name),
             Simple_Name (Relative_Name), Extension)));
   end Compose;

end Ada.Directories.Hierarchical_File_Names;
