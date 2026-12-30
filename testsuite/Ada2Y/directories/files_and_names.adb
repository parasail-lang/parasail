--  Files in a directory that this program creates and deletes
with Ada.Calendar; use Ada.Calendar;
with Ada.Directories; use Ada.Directories;
with Ada.Directories.Hierarchical_File_Names;
with Ada.Exceptions; use Ada.Exceptions;
with Ada.Text_IO;
procedure Files_And_Names is
   package IO renames Ada.Text_IO;
   package Names renames Ada.Directories.Hierarchical_File_Names;

   Start : constant Time := Clock;
   Top   : constant String := Current_Directory;

   procedure Create (Name, Text : String) is
      F : IO.File_Type;
   begin
      IO.Create (F, IO.Out_File, Name);
      IO.Put (F, Text);
      IO.Close (F);
   end Create;

   procedure Show (Pattern : String; Filter : Filter_Type) is
      --  The order of the entries is not defined, so sort them
      type Name is record
         Text   : String (1 .. 12) := (others => ' ');
         Kind   : File_Kind;
         Length : File_Size;
      end record;
      Found : array (1 .. 10) of Name;
      Last  : Natural := 0;

      procedure Add (Item : Directory_Entry_Type) is
         Simple : constant String := Simple_Name (Item);
         Place  : Positive := Last + 1;
      begin
         if Simple in "." | ".." then
            return;
         end if;
         pragma Assert (Full_Name (Item) = Full_Name (Simple));
         if Kind (Item) = Ordinary_File then
            pragma Assert
              (Modification_Time (Item) = Modification_Time (Simple));
            pragma Assert (Modification_Time (Item) - Start in -2.0 .. 60.0);
         end if;
         while Place > 1
           and then Found (Place - 1).Text (Simple'Range) > Simple
         loop
            Found (Place) := Found (Place - 1);
            Place := Place - 1;
         end loop;
         Found (Place) := (Kind => Kind (Item), others => <>);
         Found (Place).Text (Simple'Range) := Simple;
         Found (Place).Length :=
           (if Kind (Item) = Ordinary_File then Size (Item) else 0);
         Last := Last + 1;
      end Add;
   begin
      IO.Put_Line ("Pattern """ & Pattern & """");
      Search (Current_Directory, Pattern, Filter, Add'Access);
      for N of Found (1 .. Last) loop
         IO.Put_Line ("  " & N.Text & N.Kind'Image & N.Length'Image);
      end loop;
   end Show;

   procedure Try (Which : Positive) is
      Search : Search_Type;
      Item   : Directory_Entry_Type;
   begin
      case Which is
         when 1 => Set_Directory ("nowhere");
         when 2 => Delete_File ("nothing.txt");
         when 3 => Delete_Directory ("inner");
         when 4 => Rename ("one.txt", "two.txt");
         when 5 => Get_Next_Entry (Search, Item);
         when 6 => IO.Put_Line (Simple_Name (Item));
         when 7 => IO.Put_Line (Size ("nothing.txt")'Image);
         when 8 => Start_Search (Search, "nowhere", "");
         when 9 => IO.Put_Line (Containing_Directory ("/"));
         when others => IO.Put_Line (Compose ("a", "b/c"));
      end case;
      IO.Put_Line (Which'Image & " no exception");
   exception
      when E : Name_Error | Use_Error | Status_Error =>
         IO.Put_Line (Which'Image & " " & Exception_Name (E));
   end Try;

begin
   if Exists ("tmp_files") then
      Delete_Tree ("tmp_files");
   end if;
   Create_Path ("tmp_files/inner/most");
   Set_Directory ("tmp_files");
   IO.Put_Line (Simple_Name (Current_Directory) & " in "
     & Boolean'Image (Containing_Directory (Current_Directory) = Top));

   Create ("one.txt", "first");
   Create ("two.txt", "the second");
   Create ("three.dat", "");
   Copy_File ("two.txt", "inner/four.txt");
   Show ("", (others => True));
   Show ("t*", (Ordinary_File => True, others => False));
   Show ("*.txt", (others => True));
   Show ("*", (Directory => True, others => False));
   for I in 1 .. 10 loop
      Try (I);
   end loop;

   Rename ("inner/four.txt", "four");
   IO.Put_Line (Exists ("four")'Image & Exists ("inner/four.txt")'Image
     & Kind ("inner")'Image & Kind ("four")'Image & Size ("four")'Image);

   IO.Put_Line (Compose ("a/b", "c", "adb") & " "
     & Base_Name ("x/c.d.adb") & " " & Extension ("x/c.d.adb") & " "
     & Simple_Name ("/x/y") & " " & Containing_Directory ("/x/y"));
   IO.Put_Line (Names.Is_Simple_Name ("a.b")'Image
     & Names.Is_Simple_Name ("a/b")'Image
     & Names.Is_Root_Directory_Name ("/")'Image
     & Names.Is_Full_Name ("/a")'Image
     & Names.Is_Relative_Name ("a/b")'Image
     & Names.Is_Parent_Directory_Name ("..")'Image
     & Names.Is_Current_Directory_Name ("..")'Image);
   IO.Put_Line (Names.Initial_Directory ("a/b/c") & " "
     & Names.Relative_Name ("a/b/c")
     & " " & Names.Compose ("a", "b/c", "d"));

   Set_Directory (Top);
   Delete_Tree ("tmp_files");
   IO.Put_Line (Exists ("tmp_files")'Image);
end Files_And_Names;
