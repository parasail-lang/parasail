------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2021, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

with Ada.Text_IO;
use  Ada.Text_IO;

with PSC.Ada_Aspects;
with PSC.Ada_Issues;
with PSC.Command_Input;
with PSC.Languages;
with PSC.Messages;
with PSC.Strings;
with PSC.Trees.Semantics;
with PSC.Trees.Semantics.Library_Units;
with PSC.Interpreter;

with Ada.Characters.Handling;
with Ada.Command_Line; use Ada.Command_Line;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Directories;
with Ada.Environment_Variables;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with GNAT.OS_Lib;

package body PSC.Syntax is

   Show_Tokens : constant Boolean := False;
      --  Set to True to separate tokens in listing

   function Cur_Source_Pos return Source_Positions.Source_Position is
   --  Return File/Lines/Char_Count as a source-position
      use Source_Positions;
      Result : Source_Position :=
        (File => Strings.Index (Cur_File), Line => Line_Number (lines),
         Col => Column_Number (Char_Count),
         End_Line => 0, End_Col => 0);
   begin
      --  TBD: "gcc" prefers column count rather than character count
      --       while "vim -q" prefers a character count.
      return Result;
   end Cur_Source_Pos;

   procedure Display_Linenum is
   --  Display current line number for listing
      Line_Number_String : constant String := Integer'Image (Lines + 1);
   begin
      Lines := Lines + 1;
      if Echo_Input then
         Put (Line_Number_String);
         for I in 1 .. 5 - Integer (Line_Number_String'Length) loop
            Ada.Text_IO.Put (" ");
         end loop;
      end if;
      Col_Count := 0;
      Char_Count := 0;

   end Display_Linenum;

   procedure Echo_Token (Token : String) is
   --  Update Char_Count/Col_Count, and display current token
   --  if Echo_Input.
   begin
      if Echo_Input and then Show_Tokens then
         --  Separate tokens in the input with a "$"
         Ada.Text_IO.Put ('$');
      end if;
      Char_Count := Char_Count + Token'Length;
      for I in Token'Range loop
         if Token (I) = ASCII.HT then
            --  Expand tab
            declare
               Next_Tab_Stop : constant Natural :=
                 Col_Count + Spaces_Per_Tab -
                   Col_Count mod Spaces_Per_Tab;
            begin
               if Echo_Input then
                  for J in Col_Count .. Next_Tab_Stop loop
                     Ada.Text_IO.Put (' ');
                  end loop;
               end if;
               Col_Count := Next_Tab_Stop;
            end;
         else
            if Echo_Input then
               Ada.Text_IO.Put (Token (I));
            end if;
            Col_Count := Col_Count + 1;
         end if;
      end loop;
   end Echo_Token;

   function Lower (S : String) return String
     renames Ada.Characters.Handling.To_Lower;

   package Spelling_Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (String, Strings.U_String, "=" => Strings."=");

   Spellings : Spelling_Maps.Map;
   --  The first spelling seen of each identifier, indexed by the
   --  identifier in lower case

   Fold_Case : Boolean := False;
   --  Set by "-fold-case".  True means that the spelling of an identifier
   --  that is first seen in strict Ada is all lower case.  The compiler needs
   --  this, because names of link symbols and of type descriptors must be the
   --  same in all files of a program, even if one of them has
   --  "with ada.text_io;" and another one "with Ada.Text_IO;".

   function Canonical_Spelling (Id : String) return Strings.U_String is
      Key : constant String := Lower (Id);
      Position : Spelling_Maps.Cursor := Spellings.Find (Key);
      Inserted : Boolean;
   begin
      if not Spelling_Maps.Has_Element (Position) then
         Spellings.Insert
           (Key, Strings.String_Lookup (if Fold_Case then Key else Id),
            Position, Inserted);
      end if;
      return Spelling_Maps.Element (Position);
   end Canonical_Spelling;

   procedure Note_Spelling (Id : String) is
      Key : constant String := Lower (Id);
   begin
      if not Spellings.Contains (Key) then
         Spellings.Insert (Key, Strings.String_Lookup (Id));
      end if;
   end Note_Spelling;

   procedure Note_Attribute_Spellings;
   --  Note the usual spellings of the attribute names, some of which
   --  are reserved words

   procedure Note_Attribute_Spellings is
      Names : constant Strings.U_String_Array := Strings.Tokenize
        ("Access Address Adjacent Aft Alignment Base Bit_Order Body_Version "
         & "Callable Caller Ceiling Class Component_Size Compose "
         & "Constrained Copy_Sign Count Definite Delta Denorm Digits "
         & "Exponent External_Tag First First_Bit First_Valid Floor Fore "
         & "Fraction Identity Image Input Last Last_Bit Last_Valid "
         & "Leading_Part Length "
         & "Machine Max Max_Size_In_Storage_Elements Min Mod Model "
         & "Modulus Output Partition_ID Pos Position Pred Priority Range "
         & "Read Reduce Parallel_Reduce Remainder Result Round Rounding Safe_First "
         & "Safe_Last Scale Scaling Size Small Storage_Pool Storage_Size "
         & "Succ Tag Terminated Truncation Unbiased_Rounding "
         & "Unchecked_Access Val Valid Value Version Wide_Image "
         & "Wide_Value Wide_Width Width Write Old Update");
   begin
      for Name of Names loop
         Note_Spelling (Strings.To_String (Name));
      end loop;
      --  The front end refers to System.Address
      Note_Spelling ("System");
      Note_Spelling ("Address");
      Note_Spelling ("Value");

      --  The front end also builds trees that use the following names, so
      --  "with ada.streams;" must not be what determines their spelling.
      --  The same goes for names that it compares with, such as "Finalize".
      for Name of Strings.U_String_Array'(Strings.Tokenize
        ("Ada Streams Root_Stream_Type Stream Item Exceptions Finalization "
         & "Controlled Limited_Controlled Tags Task_Identification Task_Id "
         & "Initialize Adjust Finalize Cursor Has_Element Left Right "
         & "Constant_Indexing Variable_Indexing Default_Iterator "
         & "Iterator_Element Implicit_Dereference Forward_Iterator "
         & "Reversible_Iterator Convention Import External_Name Link_Name "
         & "Pre Post Precondition Postcondition Standard Interfaces "
         & "Next Previous "
         & "Strings Text_Buffers Root_Buffer_Type Image_Buffer Image_Text "
         & "Wide_Wide_Put Until_Time Unchecked_Conversion "
         & "Parallel_Iterator Parallel_Reversible_Iterator Chunk_Count "
         & "Split_Into_Chunks "
         & "A2X_Put_Bytes A2X_Get_Bytes A2X_Put_Tag A2X_Get_Tag"))
      loop
         Note_Spelling (Strings.To_String (Name));
      end loop;
   end Note_Attribute_Spellings;

   function Fold_Name (Name : String) return String;
   --  Return Name with each identifier in its canonical spelling, if it
   --  has one

   function Fold_Name (Name : String) return String is
      Result : String := Name;
      First : Positive := Name'First;
   begin
      for I in Name'First .. Name'Last + 1 loop
         if I > Name'Last
           or else not
             (Ada.Characters.Handling.Is_Alphanumeric (Name (I))
               or else Name (I) = '_')
         then
            declare
               Position : constant Spelling_Maps.Cursor :=
                 Spellings.Find (Lower (Name (First .. I - 1)));
            begin
               if Spelling_Maps.Has_Element (Position) then
                  Result (First .. I - 1) :=
                    Strings.To_String (Spelling_Maps.Element (Position));
               end if;
            end;
            First := I + 1;
         end if;
      end loop;
      return Result;
   end Fold_Name;

   function Is_Command_Flag (Flag : String) return Boolean is
     (Flag = "-command" or else Flag = "-run");
   --  Return True if the rest of the command line is a command

   function Flag_Takes_Value (Flag : String) return Boolean is
     (Flag = "-debug" or else Flag = "-listing" or else Flag = "-servers"
        or else Flag = "-parcalls" or else Flag = "-parloops"
        or else Flag = "-lang" or else Flag = "-language"
        or else Flag = "-I" or else Flag = "-share"
        or else Flag = "-assertions"
        or else PSC.Ada_Issues.Is_Flag (Flag));
   --  Return True if Flag is followed on the command line by a value

   function Is_Standard_Library_File
     (File_Name : String; Parsers : Parser_Array) return Boolean is
   --  Return True if the simple name of File_Name is "aaa.<suffix>",
   --  where <suffix> is the interface suffix of one of the Parsers.
      Simple : constant String := Ada.Directories.Simple_Name (File_Name);
   begin
      for P of Parsers loop
         if Simple = "aaa." & Languages.Interface_Suffix (P.Language) then
            return True;
         end if;
      end loop;
      return False;
   exception
      when Ada.Directories.Name_Error =>
         return False;
   end Is_Standard_Library_File;

   function Expand_Tilde (Dir : String) return String is
   --  Replace a leading "~" (alone or followed by "/") with $HOME.
   --  The shell leaves a "~" unexpanded in a PATH set with quotes, yet
   --  still expands it when searching PATH itself.
      use Ada.Environment_Variables;
   begin
      if Dir'Length > 0
        and then Dir (Dir'First) = '~'
        and then (Dir'Length = 1 or else Dir (Dir'First + 1) = '/')
        and then Exists ("HOME")
      then
         return Value ("HOME") & Dir (Dir'First + 1 .. Dir'Last);
      else
         return Dir;
      end if;
   end Expand_Tilde;

   function Locate_On_Path (Cmd : String) return String is
   --  Return the name of the executable file Cmd found by searching
   --  the directories of $PATH in order, or "" if none has it.
   --  Unlike GNAT.OS_Lib.Locate_Exec_On_Path, expand a leading "~".
      use Ada.Environment_Variables;
      use GNAT.OS_Lib;
      Path  : constant String := (if Exists ("PATH") then Value ("PATH")
                                  else "");
      First : Positive := Path'First;
      Last  : Natural;
   begin
      while First <= Path'Last + 1 loop
         Last := First;
         while Last <= Path'Last and then Path (Last) /= Path_Separator loop
            Last := Last + 1;
         end loop;

         declare
            Dir : constant String := Expand_Tilde (Path (First .. Last - 1));
            --  An empty entry means the current directory
            Candidate : constant String :=
              (if Dir = "" then "." else Dir) & Directory_Separator & Cmd;
         begin
            if Is_Regular_File (Candidate)
              and then Is_Executable_File (Candidate)
            then
               return Candidate;
            end if;
         end;

         First := Last + 1;
      end loop;
      return "";
   end Locate_On_Path;

   function Install_Directory return String is
   --  Return the installation directory, which is the parent of the
   --  directory holding this executable (following symbolic links),
   --  or "" if it cannot be determined.
      use GNAT.OS_Lib;
      Cmd : constant String := Command_Name;
   begin
      if Cmd = "" then
         return "";
      end if;

      declare
         Exe : constant String :=
           (if Ada.Strings.Fixed.Index (Cmd, "/") > 0
            then Cmd
            else Locate_On_Path (Cmd));
      begin
         if Exe = "" then
            return "";
         end if;

         declare
            Full : constant String :=
              Normalize_Pathname (Exe, Resolve_Links => True);
         begin
            return Ada.Directories.Containing_Directory
                     (Ada.Directories.Containing_Directory (Full));
         end;
      end;
   exception
      when others =>
         return "";
   end Install_Directory;

   package String_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);
   package String_Sorting is new String_Vectors.Generic_Sorting;

   function Resolved_Name (Name : String) return String is
     (GNAT.OS_Lib.Normalize_Pathname (Name, Resolve_Links => True));
   --  Return the absolute name of the file or directory, with symbolic
   --  links resolved, used to tell whether two names are the same

   function Has_Ada_Suffix
     (File_Name : String; In_Search : Boolean) return Boolean;
   --  Return True if File_Name has a suffix used for strict Ada source.
   --  In a directory search (In_Search) this is just ".ads" and ".adb",
   --  because the others, used by ACATS, have other uses too (an "a" file
   --  is usually an object library).

   function Has_Ada_Suffix
     (File_Name : String; In_Search : Boolean) return Boolean
   is
      Ext : constant String := Lower (Ada.Directories.Extension (File_Name));
   begin
      return Ext in "ads" | "adb"
        or else (not In_Search and then Ext in "ada" | "a" | "am" | "au"
                   | "dep");
   exception
      when Ada.Directories.Name_Error =>
         return False;
   end Has_Ada_Suffix;

   function Parser_For
     (File_Name : String; Parsers : Parser_Array;
      Strict_Ada_Parser : Natural) return Natural;
   --  Return the index of the first of the Parsers whose language uses
   --  the suffix of File_Name, or 0 if none does

   function Parser_For
     (File_Name : String; Parsers : Parser_Array;
      Strict_Ada_Parser : Natural) return Natural
   is
      Ext : constant String := Ada.Directories.Extension (File_Name);
   begin
      if Strict_Ada_Parser > 0
        and then Has_Ada_Suffix (File_Name, In_Search => True)
      then
         return Strict_Ada_Parser;
      end if;
      for I in Parsers'Range loop
         if Ext = Languages.Interface_Suffix (Parsers (I).Language)
           or else Ext = Languages.Body_Suffix (Parsers (I).Language)
         then
            return I;
         end if;
      end loop;
      return 0;
   end Parser_For;

   procedure Parse_Files
     (Total_Errors : out Natural; Command_Given : out Boolean;
      Command_Index : out Natural;
      Usage_Errors : out Natural;
      Unrepaired_Errors : out Natural;
      Main_File : out Strings.U_String;
      Used_Strict_Ada : out Boolean;
      Parsers : Parser_Array;
      Strict_Ada_Parser : Natural);
   --  Handle command line, and/or interactive input of file names
   --  and parse them all.
   --  Recognize "-lang <language>" to switch language parser between
   --  the parsers included in Parsers array.
   --  Command_Given is set True if "-command" (or "-run") appears on the
   --  command line.
   --  Command_Index is set to the index of the "-command" argument
   --  (the operation and its parameters follow it), or 0 if the
   --  argument loop never reached it.  The command is not executed here.
   --  Usage_Errors counts the errors (included in Total_Errors) that are
   --  due to a bad flag or flag argument, or a file that cannot be opened.
   --  Unrepaired_Errors counts the syntax errors that prevent semantic
   --  analysis.
   --  Main_File is set to the name of the last ".adb" file named on the
   --  command line, or null if there is none.
   --  Used_Strict_Ada is set True if any file was parsed as strict Ada.

   procedure Parse_Files
     (Total_Errors : out Natural; Command_Given : out Boolean;
      Command_Index : out Natural;
      Usage_Errors : out Natural;
      Unrepaired_Errors : out Natural;
      Main_File : out Strings.U_String;
      Used_Strict_Ada : out Boolean;
      Parsers : Parser_Array;
      Strict_Ada_Parser : Natural) is
      Arg_Count : constant Natural := Argument_Count;
      Arg_Index : Positive := 1;
      Syntax_Errors : Natural := 0;

      Cur_Parser_Index : Positive := Parsers'First;

      --  Directories to search for files with needed units.  The name
      --  as given is used to form the names shown in messages; the
      --  resolved name tells whether two directories are the same.
      Explicit_Dirs, Explicit_Dirs_Given : String_Vectors.Vector;
      --  The directories of the files named on the command line
      Include_Dirs, Include_Dirs_Given : String_Vectors.Vector;
      --  The directories given by "-I" flags

      Parsed_Files : String_Vectors.Vector;
      --  Resolved names of the files parsed so far

      Last_Parse_Errors : Natural := 0;
      --  The number of syntax errors found by the last Parse_One

      Last_Unrepaired_Errors : Natural := 0;
      --  The number of those that the parser could not repair with some
      --  confidence.  These prevent semantic analysis.

      function Parser_Index_For (File_Name : String) return Positive is
        (if Strict_Ada_Parser > 0
           and then Has_Ada_Suffix (File_Name, In_Search => False)
           and then Languages."=" (Parsers (Cur_Parser_Index).Language,
                                   Parsers (Strict_Ada_Parser).Language)
         then Strict_Ada_Parser
         else Cur_Parser_Index);
      --  Return the index of the parser to use for the file, given the
      --  current language

      procedure Parse_One
        (File_Name : String;
         Listing_Name : String := "";
         Quiet : Boolean := False)
      is
      --  Parse the file, producing a listing if Listing_Name is given.
      --  If Quiet, output nothing, and do not count the syntax errors
      --  in Total_Errors; the caller decides what to do with them.
         Listing_File : Ada.Text_IO.File_Type;
         Echoing_Input : constant Boolean := Echo_Input;
         Parser_Index : constant Positive := Parser_Index_For (File_Name);
         Parser : Parser_Operations renames Parsers (Parser_Index);
      begin
         if Parser_Index = Strict_Ada_Parser then
            Used_Strict_Ada := True;
         end if;

         PSC.Messages.Number_Of_Errors := 0;
         PSC.Messages.Number_Of_Unrepaired_Errors := 0;
         Last_Parse_Errors := 0;
         Last_Unrepaired_Errors := 0;

         if not Command_Given and then not Quiet then
            Ada.Text_IO.Put_Line ("Parsing " & File_Name);
         end if;

         begin
            Parser.Lexer_Open_Input (File_Name);
         exception
            when Ada.Text_IO.Name_Error =>
               Put_Line (Standard_Error, "Error: Cannot open " & File_Name);
               PSC.Trees.Semantics.Sem_Error ("Cannot open " & File_Name);
               Total_Errors := Total_Errors + 1;
               Usage_Errors := Usage_Errors + 1;
               Unrepaired_Errors := Unrepaired_Errors + 1;
               return;
         end;

         --  Remember current file name
         Cur_File := PSC.Strings.String_Lookup (File_Name);

         if Listing_Name /= "" then
         --  Redirect standard output to listing file
            begin
               Ada.Text_IO.Create
                 (Listing_File, Ada.Text_IO.Out_File, Listing_Name);
               PSC.Trees.Semantics.Give_Copyright (Listing_File);
               Ada.Text_IO.Set_Output (Listing_File);
            exception
               when others =>
                  Ada.Text_IO.Put_Line
                    (Standard_Error,
                     "Error: Cannot create " & Listing_Name);
            end;
         else
            --  Don't echo input if no listing file
            Echo_Input := False;
         end if;

         Lines := 0;

         Display_Linenum;

         Parser.Lexer_Init.all;

         PSC.Trees.Semantics.Start_New_Source_File;

         declare
            use Ada.Exceptions;
         begin
            Parser.Yyparse.all;
         exception

            when E : others =>
               if Exception_Identity (E) /= Parser.Syn_Err then
                  --  Announce exception unless is simply "Syntax_Error."
                  PSC.Messages.Put_Message
                    ("Exception raised: " &
                        Ada.Exceptions.Exception_Information (E),
                     Src_Pos => Cur_Source_Pos,
                     Message_Kind => "Info");
               end if;

               PSC.Messages.Put_Message
                 ("skipping to end of file",
                  Src_Pos => Cur_Source_Pos,
                  Message_Kind => "Fatal syntax error");
               PSC.Messages.Number_Of_Errors :=
                 PSC.Messages.Number_Of_Errors + 1;
               PSC.Messages.Number_Of_Unrepaired_Errors :=
                 PSC.Messages.Number_Of_Unrepaired_Errors + 1;
         end;

         Parser.Lexer_Close_Input.all;

         if Listing_Name /= "" then
            --  Close listing file and reset Current_Output to Standard_Output.
            Ada.Text_IO.Set_Output (Ada.Text_IO.Standard_Output);
            Ada.Text_IO.Close (Listing_File);
         end if;

         Last_Parse_Errors := PSC.Messages.Number_Of_Errors;
         Last_Unrepaired_Errors :=
           (if Parser_Index = Strict_Ada_Parser
            then PSC.Messages.Number_Of_Unrepaired_Errors
            else Last_Parse_Errors);
         if not Quiet then
            if Last_Parse_Errors > 0 then
               Put (Standard_Error, Integer'Image (Last_Parse_Errors));
               Put_Line
                 (Standard_Error, " syntax errors found in " & File_Name);
            end if;
            Total_Errors := Total_Errors + Last_Parse_Errors;
            Unrepaired_Errors := Unrepaired_Errors + Last_Unrepaired_Errors;
         end if;

         --  Restore Echo_Input to its original state
         Echo_Input := Echoing_Input;

      end Parse_One;

      procedure Add_Directory
        (Dirs, Dirs_Given : in out String_Vectors.Vector; Dir : String);
      --  Add the directory to Dirs, if it is not there already

      procedure Add_Directory
        (Dirs, Dirs_Given : in out String_Vectors.Vector; Dir : String)
      is
         Resolved : constant String := Resolved_Name (Dir);
      begin
         if not Dirs.Contains (Resolved) then
            Dirs.Append (Resolved);
            Dirs_Given.Append (Dir);
         end if;
      end Add_Directory;

      procedure Parse_Explicit
        (File_Name : String; Listing_Name : String := "");
      --  Parse a file named on the command line (or the standard library),
      --  and remember its directory as one to search

      procedure Parse_Explicit
        (File_Name : String; Listing_Name : String := "")
      is
         Is_Stdlib : constant Boolean :=
           Is_Standard_Library_File (File_Name, Parsers);
      begin
         PSC.Trees.Semantics.Library_Units.Set_Origin
           (PSC.Trees.Semantics.Library_Units.Explicit_File,
            File => File_Name,
            Is_Standard_Library => Is_Stdlib,
            Is_Strict_Ada =>
              Parser_Index_For (File_Name) = Strict_Ada_Parser);
         Parse_One (File_Name, Listing_Name);
         Parsed_Files.Append (Resolved_Name (File_Name));
         if not Is_Stdlib then
            declare
               Dir : constant String :=
                 Ada.Directories.Containing_Directory (File_Name);
            begin
               Add_Directory
                 (Explicit_Dirs, Explicit_Dirs_Given,
                  (if Dir = "" then "." else Dir));
            end;
         end if;
      exception
         when Ada.Directories.Name_Error | Ada.Directories.Use_Error =>
            null;  --  No directory to search
      end Parse_Explicit;

      procedure Search_Directories (Num_Errors : out Natural);
      --  Parse the files in the search directories that might hold needed
      --  units: first the directories of the files named on the command
      --  line, then those given by "-I" flags, stopping once no more
      --  units could be needed.  Report the syntax errors of a searched
      --  file only if one of its units is needed, or if its name (less
      --  the suffix, and for a child unit, the parent's part) is used in
      --  a needed unit, so that it might have been meant to define one.
      --  These are counted in Total_Errors.  Num_Errors is set to the
      --  number of other errors, namely needed units found twice in
      --  one directory.

      procedure Search_Directories (Num_Errors : out Natural) is
         package LU renames PSC.Trees.Semantics.Library_Units;
         use type PSC.Languages.Language_Enum;

         Dirs : String_Vectors.Vector := Explicit_Dirs;
         Dirs_Given : String_Vectors.Vector := Explicit_Dirs_Given;

         type Searched_File is record
            File : PSC.Strings.U_String;
            Errors : Natural;
            Unrepaired_Errors : Natural;
            Legality_Errors : Natural;
            Saved : PSC.Messages.Captured_Messages;
         end record;

         package Searched_Vectors is
           new Ada.Containers.Vectors (Positive, Searched_File);
         Searched : Searched_Vectors.Vector;

         Unresolved_Imports, Search_Might_Help : Boolean;

         Run_Time_Dir : constant String :=
           (if Strict_Ada_Parser = 0 or else Install_Directory = "" then ""
            else Install_Directory & "/lib/ada_rts");
         --  The units of the Ada run-time library

         Names_Tried : LU.String_Vectors.Vector;
         --  File names tried by Find_Files_By_Name

         procedure Parse_Searched
           (File_Name, Resolved : String;
            Parser_Index : Positive; Dir_Index : Positive);
         --  Parse a file found by searching

         procedure Find_Files_By_Name;
         --  Parse the files that, going by their names, hold units needed
         --  by strict Ada units, until no more are found.  The unit
         --  Ada.Text_IO, for example, is in ada-text_io.ads and
         --  ada-text_io.adb.  The run-time library comes after the other
         --  directories.

         function Might_Define_Needed_Unit (File_Name : String) return Boolean;
         --  Return True if the name of the file suggests that it was meant
         --  to define a unit used in a needed unit

         function Might_Define_Needed_Unit (File_Name : String) return Boolean
         is
            Base : constant String := Ada.Directories.Base_Name (File_Name);
            Last_Part_First : Positive := Base'First;
         begin
            --  For a child unit "A.B" the file is often "a-b" or "a.b"
            for I in Base'Range loop
               if Base (I) = '-' or else Base (I) = '.' then
                  Last_Part_First := I + 1;
               end if;
            end loop;
            return Last_Part_First <= Base'Last
              and then PSC.Trees.Semantics.Library_Units.Name_Is_Used
                (Base (Last_Part_First .. Base'Last));
         end Might_Define_Needed_Unit;

         Saved_Parser_Index : constant Positive := Cur_Parser_Index;
         Saved_Language : constant PSC.Languages.Language_Enum :=
           PSC.Languages.Language;

         function Files_In (Dir : String) return String_Vectors.Vector;
         --  Return the simple names of the ordinary files in Dir, sorted

         function Files_In (Dir : String) return String_Vectors.Vector is
            use Ada.Directories;
            Result : String_Vectors.Vector;
            Search : Search_Type;
            Item : Directory_Entry_Type;
         begin
            Start_Search
              (Search, Dir, "",
               (Ordinary_File => True, others => False));
            while More_Entries (Search) loop
               Get_Next_Entry (Search, Item);
               Result.Append (Simple_Name (Item));
            end loop;
            End_Search (Search);
            String_Sorting.Sort (Result);
            return Result;
         exception
            when Ada.Directories.Name_Error | Ada.Directories.Use_Error =>
               return Result;
         end Files_In;

         procedure Parse_Searched
           (File_Name, Resolved : String;
            Parser_Index : Positive; Dir_Index : Positive)
         is
            Legality_Errors : constant Natural :=
              PSC.Trees.Semantics.Num_Legality_Errors;
            Saved : PSC.Messages.Captured_Messages;
         begin
            Cur_Parser_Index := Parser_Index;
            if Parsers (Parser_Index).Language /= PSC.Languages.Language then
               PSC.Trees.Semantics.Set_Language
                 (Parsers (Parser_Index).Language);
            end if;

            LU.Set_Origin
              (LU.Search_File, File => File_Name, Dir_Index => Dir_Index,
               Is_Strict_Ada => Parser_Index = Strict_Ada_Parser);
            PSC.Messages.Begin_Capture;
            PSC.Trees.Semantics.Num_Legality_Errors := 0;
            Parse_One (File_Name, Quiet => True);
            PSC.Messages.End_Capture (Saved);

            Parsed_Files.Append (Resolved);
            Searched.Append
              ((File => PSC.Strings.String_Lookup (File_Name),
                Errors => Last_Parse_Errors,
                Unrepaired_Errors => Last_Unrepaired_Errors,
                Legality_Errors => PSC.Trees.Semantics.Num_Legality_Errors,
                Saved => Saved));
            PSC.Trees.Semantics.Num_Legality_Errors := Legality_Errors;
         end Parse_Searched;

         type Found_Files is array (1 .. 2) of Boolean;
         --  Whether the specification and the body were found

         procedure Find_Files_By_Name is

            procedure Try
              (Dir, Dir_Given, Name : String; Dir_Index : Positive;
               Found : in out Found_Files);
            --  Parse the files for Name in Dir, if not already parsed, and
            --  not found in another directory, and record them in Found

            procedure Try
              (Dir, Dir_Given, Name : String; Dir_Index : Positive;
               Found : in out Found_Files)
            is
               Files : constant array (1 .. 2) of String (1 .. 4) :=
                 (".ads", ".adb");
            begin
               for I in Files'Range loop
                  if not Found (I)
                    and then Ada.Directories.Exists
                      (Dir & "/" & Name & Files (I))
                  then
                     Found (I) := True;
                     declare
                        Suffix : String renames Files (I);
                        Resolved : constant String :=
                          Resolved_Name (Dir & "/" & Name & Suffix);
                     begin
                        if not Parsed_Files.Contains (Resolved) then
                           Parse_Searched
                             ((if Dir_Given = "." then Name & Suffix
                               else Dir_Given & "/" & Name & Suffix),
                              Resolved, Strict_Ada_Parser, Dir_Index);
                        end if;
                     end;
                  end if;
               end loop;
            end Try;

            Some_Tried : Boolean := True;
         begin
            if Strict_Ada_Parser = 0 then
               return;
            end if;

            while Some_Tried loop
               Some_Tried := False;
               for Name of LU.File_Names_Needed loop
                  if not Names_Tried.Contains (Name) then
                     Names_Tried.Append (Name);
                     Some_Tried := True;
                     declare
                        Is_Defined : constant Boolean := LU.Is_Defined (Name);
                        Found : Found_Files := (others => False);
                     begin
                        for D in 1 .. Dirs.Last_Index loop
                           Try (Dirs (D), Dirs_Given (D), Name, D, Found);
                           exit when Found = (1 .. 2 => True);
                        end loop;
                        if Found = (1 .. 2 => False) and then not Is_Defined
                          and then Run_Time_Dir /= ""
                        then
                           Try
                             (Run_Time_Dir, Run_Time_Dir, Name,
                              Dirs.Last_Index + 1, Found);
                        end if;
                     end;
                  end if;
               end loop;
               if Some_Tried then
                  LU.Compute_Needed_Units
                    (Unresolved_Imports, Search_Might_Help);
               end if;
            end loop;
         end Find_Files_By_Name;

      begin  --  Search_Directories
         Num_Errors := 0;

         for I in 1 .. Include_Dirs.Last_Index loop
            if not Dirs.Contains (Include_Dirs (I)) then
               Dirs.Append (Include_Dirs (I));
               Dirs_Given.Append (Include_Dirs_Given (I));
            end if;
         end loop;

         if Dirs.Is_Empty then
            return;
         end if;

         LU.Search_Directories := LU.String_Vectors.Empty_Vector;
         for Dir of Dirs loop
            LU.Search_Directories.Append (Dir);
         end loop;
         if Run_Time_Dir /= "" then
            LU.Search_Directories.Append (Run_Time_Dir);
         end if;

         LU.Compute_Needed_Units (Unresolved_Imports, Search_Might_Help);
         Find_Files_By_Name;

         for D in 1 .. Dirs.Last_Index loop
            exit when not Search_Might_Help;

            for Simple of Files_In (Dirs (D)) loop
               declare
                  File_Name : constant String :=
                    (if Dirs_Given (D) = "." then Simple
                     else Dirs_Given (D) & "/" & Simple);
                  Resolved : constant String :=
                    Resolved_Name (Dirs (D) & "/" & Simple);
                  Parser_Index : constant Natural :=
                    Parser_For (Simple, Parsers, Strict_Ada_Parser);
               begin
                  if Parser_Index > 0
                    and then not Parsed_Files.Contains (Resolved)
                    and then not Is_Standard_Library_File (Simple, Parsers)
                  then
                     Parse_Searched (File_Name, Resolved, Parser_Index, D);
                  end if;
               end;
            end loop;

            LU.Compute_Needed_Units (Unresolved_Imports, Search_Might_Help);
         end loop;
         Find_Files_By_Name;

         --  Back to the parser in use before the search
         Cur_Parser_Index := Saved_Parser_Index;
         if PSC.Languages.Language /= Saved_Language then
            PSC.Trees.Semantics.Set_Language (Saved_Language);
         end if;

         --  Report on the searched files that matter
         for S of Searched loop
            declare
               File_Name : constant String := PSC.Strings.To_String (S.File);
            begin
               if LU.File_Is_Needed (File_Name)
                 or else (S.Errors > 0
                           and then Might_Define_Needed_Unit (File_Name))
               then
                  if not Command_Given then
                     Ada.Text_IO.Put_Line
                       ("Parsing " & File_Name & " (found by search)");
                  end if;
                  PSC.Messages.Replay (S.Saved);
                  PSC.Trees.Semantics.Num_Legality_Errors :=
                    PSC.Trees.Semantics.Num_Legality_Errors
                      + S.Legality_Errors;
                  if S.Errors > 0 then
                     Put (Standard_Error, Integer'Image (S.Errors));
                     Put_Line
                       (Standard_Error,
                        " syntax errors found in " & File_Name);
                     Total_Errors := Total_Errors + S.Errors;
                     Unrepaired_Errors :=
                       Unrepaired_Errors + S.Unrepaired_Errors;
                  end if;
               end if;
            end;
         end loop;

         LU.Report_Ambiguous_Units (Num_Errors);
      end Search_Directories;

   begin  --  Parse_Files

      Total_Errors := 0;
      Unrepaired_Errors := 0;
      Command_Given := False;
      Command_Index := 0;
      Usage_Errors := 0;
      Main_File := Strings.Null_U_String;
      Used_Strict_Ada := False;

      if Ada.Environment_Variables.Exists ("A2XI_SHARE") then
         --  Same as "-share"; makes it possible to run test suites both ways
         declare
            Ignore : Boolean;
         begin
            PSC.Trees.Semantics.Set_Sharing
              (Ada.Environment_Variables.Value ("A2XI_SHARE"), Ignore);
         end;
      end if;

      --  Flags for the parser also concern the files named before them
      PSC.Ada_Aspects.Ignore_Assertions := False;
      PSC.Ada_Aspects.Warnings_Off := False;
      for I in 1 .. Arg_Count loop
         exit when Is_Command_Flag (Argument (I));
         if Argument (I) = "-no-aspect-warnings" then
            PSC.Ada_Aspects.Warnings_Off := True;
         elsif Argument (I) = "-assertions" and then I < Arg_Count then
            PSC.Ada_Aspects.Ignore_Assertions := Argument (I + 1) = "ignore";
         elsif Argument (I) = "-all-ai-uses" then
            PSC.Ada_Issues.Report_All_Uses := True;
         elsif PSC.Ada_Issues.Is_Flag (Argument (I)) and then I < Arg_Count
         then
            declare
               Ignore : Boolean;
            begin
               PSC.Ada_Issues.Set_Flag
                 (Argument (I), Argument (I + 1), Ignore);
            end;
         end if;
      end loop;

      --  See whether a "-command" has been given.
      --  If so, eliminate extraneous output.
      for I in 1 .. Arg_Count loop
         if Is_Command_Flag (Argument (I)) then
            Command_Given := True;
            --  Change listing default to off
            Echo_Input := False;
            PSC.Trees.Semantics.List_Routine_Instructions := False;
            exit;
         end if;
      end loop;

      if not Command_Given then
         PSC.Trees.Semantics.Give_Copyright (Current_Output);
      end if;

      if Arg_Count > 0 then
         --  Parse the standard library first, from <install>/lib,
         --  unless it is named on the command line.
         declare
            Stdlib_Given : Boolean := False;
            I : Positive := 1;
         begin
            while I <= Arg_Count loop
               declare
                  Arg : String renames Argument (I);
               begin
                  exit when Is_Command_Flag (Arg);
                  if Arg'Length > 0 and then Arg (Arg'First) = '-' then
                     if Flag_Takes_Value (Arg) then
                        --  Skip the flag's value
                        I := I + 1;
                     end if;
                  elsif Is_Standard_Library_File (Arg, Parsers) then
                     Stdlib_Given := True;
                     exit;
                  end if;
               end;
               I := I + 1;
            end loop;

            if not Stdlib_Given then
               declare
                  Install : constant String := Install_Directory;
                  Stdlib : constant String :=
                    (if Install = "" then ""
                     else Install & "/lib/aaa." &
                       Languages.Interface_Suffix
                         (Parsers (Parsers'First).Language));
               begin
                  if Stdlib = ""
                    or else not Ada.Directories.Exists (Stdlib)
                  then
                     Put_Line (Standard_Error,
                       "Error: Cannot find the standard library " &
                       (if Stdlib /= "" then Stdlib
                        else "(cannot locate the executable """ &
                          Command_Name & """ on PATH)") &
                       "; name it on the command line");
                     Total_Errors := Total_Errors + 1;
                     Usage_Errors := Usage_Errors + 1;
                     return;  --  quit now  --
                  end if;

                  --  Never produce a listing of the standard library
                  Parse_Explicit (Stdlib);
               end;
            end if;
         end;
      end if;

      if Arg_Count = 0 then
         loop
            declare
               --  Get file names
               In_File_Name : constant String :=
                 PSC.Command_Input.Get_Line ("Enter input files: ");
               --  Break list up into words
               Files : constant PSC.Strings.U_String_Array :=
                 PSC.Strings.Tokenize (In_File_Name);
               use PSC.Strings;
            begin
               exit when Files'Length = 0
                        or else To_String (Files (Files'First)) = "quit"
                        or else To_String (Files (Files'First)) = "exit";

               for I in 1 .. Files'Length loop
                  if Echo_Input
                    or else PSC.Trees.Semantics.List_Routine_Instructions
                  then
                     --  Produce a listing
                     Parse_One
                       (To_String (Files (I)),
                        Listing_Name => To_String (Files (I)) & ".lst");
                  else
                     --  No listing desired
                     Parse_One (To_String (Files (I)));
                  end if;
               end loop;
            end;
         end loop;
      end if;

      while Arg_Index <= Arg_Count loop
         declare
            Command_Arg : String renames Argument (Arg_Index);
         begin
            if Command_Arg (Command_Arg'First) = '-' then
               --  The argument is some kind of flag
               if Command_Arg = "-debug" then
                  declare
                     Debug_Arg : String renames Argument (Arg_Index + 1);
                     use PSC.Trees.Semantics;
                  begin
                     Arg_Index := Arg_Index + 1;
                     if Debug_Arg = "on" then
                        Turn_On_Debugging;
                     elsif Debug_Arg = "off" then
                        Turn_Off_Debugging;
                     else
                        case Debug_Arg (Debug_Arg'First) is
                           when '-' | '+' | '0' .. '9' =>
                              declare
                                 Arg_Val : constant Integer :=
                                   Integer'Value (Debug_Arg);
                              begin
                                 if Arg_Val < 0 then
                                    Turn_Off_Debugging (-Arg_Val);
                                 else
                                    Turn_On_Debugging (+Arg_Val);
                                 end if;
                              end;
                           when others =>
                              Put_Line
                                (" -debug argument " &
                                 Debug_Arg &
                                 " not understood.");
                              Total_Errors := Total_Errors + 1;
                              Usage_Errors := Usage_Errors + 1;
                        end case;
                     end if;
                  end;
               elsif Command_Arg = "-listing" then
                  declare
                     Listing_Arg : String renames Argument (Arg_Index + 1);
                     use PSC.Trees.Semantics;
                  begin
                     Arg_Index := Arg_Index + 1;
                     if Listing_Arg = "on" then
                        Echo_Input                                    := True;
                        PSC.Trees.Semantics.List_Routine_Instructions := True;
                     elsif Listing_Arg = "off" then
                        Echo_Input                                    := False;
                        PSC.Trees.Semantics.List_Routine_Instructions := False;
                     else
                        Put_Line
                          (" -listing argument " &
                           Listing_Arg &
                           " not understood; must be ""on"" or ""off"".");
                        Total_Errors := Total_Errors + 1;
                        Usage_Errors := Usage_Errors + 1;
                     end if;
                  end;
               elsif Command_Arg = "-servers" then
                  declare
                     Servers_Arg : String renames Argument (Arg_Index + 1);
                     use PSC.Trees.Semantics;
                  begin
                     Arg_Index := Arg_Index + 1;
                     PSC.Interpreter.Set_Server_Count
                       (Integer'Value (Servers_Arg));
                  exception
                     when others =>
                        Put_Line
                          (" -servers argument " &
                           Servers_Arg &
                           " not understood; must be number of " &
                           "thread servers to allow");
                        Total_Errors := Total_Errors + 1;
                        Usage_Errors := Usage_Errors + 1;
                  end;
               elsif Command_Arg = "-parcalls" then
                  declare
                     Parcalls_Arg : String renames Argument (Arg_Index + 1);
                     use PSC.Trees.Semantics;
                  begin
                     Arg_Index := Arg_Index + 1;
                     if Parcalls_Arg = "on" then
                        PSC.Trees.Semantics.Insert_Implicit_Parallel_Calls :=
                          True;
                     elsif Parcalls_Arg = "off" then
                        PSC.Trees.Semantics.Insert_Implicit_Parallel_Calls :=
                          False;
                     else
                        Put_Line
                          (" -parcalls argument " &
                           Parcalls_Arg &
                           " not understood; must be ""on"" or ""off"".");
                        Total_Errors := Total_Errors + 1;
                        Usage_Errors := Usage_Errors + 1;
                     end if;
                  end;
               elsif Command_Arg = "-parloops" then
                  declare
                     Parloops_Arg : String renames Argument (Arg_Index + 1);
                     use PSC.Trees.Semantics;
                  begin
                     Arg_Index := Arg_Index + 1;
                     if Parloops_Arg = "on" then
                        PSC.Trees.Semantics.Insert_Implicit_Parallel_Loops :=
                          True;
                     elsif Parloops_Arg = "off" then
                        PSC.Trees.Semantics.Insert_Implicit_Parallel_Loops :=
                          False;
                     else
                        Put_Line
                          (" -parloops argument " &
                           Parloops_Arg &
                           " not understood; must be ""on"" or ""off"".");
                        Total_Errors := Total_Errors + 1;
                        Usage_Errors := Usage_Errors + 1;
                     end if;
                  end;
--             elsif Command_Arg = "-virt"
--               or else Command_Arg = "-virtual"
--             then
--                PSC.Interpreter.Virt_Is_Phys := False;
--                Put_Line ("Objects now using virtual addresses.");

--             elsif Command_Arg = "-phys"
--               or else Command_Arg = "-physical"
--             then
--                PSC.Interpreter.Virt_Is_Phys := True;
--                Put_Line ("Objects now using physical addresses.");

               elsif Command_Arg = "-lang"
                 or else Command_Arg = "-language"
               then
                  declare
                     Lang_Arg : String renames Argument (Arg_Index + 1);
                     use PSC.Trees.Semantics;
                     Parser_Found : Boolean := False;
                  begin
                     Arg_Index := Arg_Index + 1;

                     declare
                        Lang_Enum : PSC.Languages.Language_Enum;
                        use type PSC.Languages.Language_Enum;
                     begin
                        Lang_Enum :=
                          PSC.Languages.Language_Enum'Value (Lang_Arg);
                           --  raises Constraint_Error if not a valid
                           --  enumeral string.

                        for I in Parsers'Range loop
                           if Parsers (I).Language = Lang_Enum then
                              Cur_Parser_Index := I;
                              Parser_Found := True;
                              if Lang_Enum /= PSC.Languages.Language then
                                 PSC.Trees.Semantics.Set_Language (Lang_Enum);
                                 if not Command_Given then
                                    New_Line;
                                    Put_Line ("Language now " & Lang_Arg);
                                 end if;
                              end if;
                              exit;
                           end if;
                        end loop;
                     exception
                        when others =>
                           null;  -- Parser_Found still False
                     end;

                     if not Parser_Found then
                        Put_Line
                          ("-lang argument """ &
                           Lang_Arg &
                           """ not among languages supported:");
                        for I in Parsers'Range loop
                           Put_Line ("  " & PSC.Languages.Language_Enum'Image
                             (Parsers (I).Language));
                        end loop;
                        Total_Errors := Total_Errors + 1;
                        Usage_Errors := Usage_Errors + 1;

                        return;  ------  Quit now
                     end if;
                  end;

               elsif Command_Arg'Length >= 2
                 and then Command_Arg
                   (Command_Arg'First .. Command_Arg'First + 1) = "-I"
               then
                  --  "-I dir" or "-Idir": a directory to search
                  declare
                     Dir : constant String :=
                       (if Command_Arg'Length > 2
                        then Command_Arg
                               (Command_Arg'First + 2 .. Command_Arg'Last)
                        elsif Arg_Index < Arg_Count
                        then Argument (Arg_Index + 1)
                        else "");
                     use Ada.Directories;
                  begin
                     if Command_Arg'Length = 2 then
                        Arg_Index := Arg_Index + 1;
                     end if;
                     if Dir = "" or else not Exists (Dir)
                       or else Kind (Dir) /= Directory
                     then
                        Put_Line (Standard_Error,
                          "Fatal error: Directory """ & Dir &
                          """ given with -I not found.");
                        Total_Errors := Total_Errors + 1;
                        Usage_Errors := Usage_Errors + 1;
                        return;  --  quit now  --
                     end if;
                     Add_Directory (Include_Dirs, Include_Dirs_Given, Dir);
                  end;

               elsif Command_Arg = "-share" then
                  --  Which instances share the body of a generic unit
                  declare
                     Rule : constant String :=
                       (if Arg_Index < Arg_Count
                        then Argument (Arg_Index + 1) else "");
                     Is_Valid : Boolean;
                  begin
                     Arg_Index := Arg_Index + 1;
                     PSC.Trees.Semantics.Set_Sharing (Rule, Is_Valid);
                     if not Is_Valid then
                        Put_Line (Standard_Error,
                          "Fatal error: -share must be followed by none, " &
                          "library, all or report.");
                        Total_Errors := Total_Errors + 1;
                        Usage_Errors := Usage_Errors + 1;
                        return;  --  quit now  --
                     end if;
                  end;

               elsif Command_Arg = "-all-errors" then
                  PSC.Trees.Semantics.Report_All_Errors := True;

               elsif Command_Arg = "-no-aspect-warnings" then
                  null;  --  Was used before the files were read

               elsif Command_Arg = "-assertions" then
                  Arg_Index := Arg_Index + 1;
                  if Arg_Index > Arg_Count
                    or else Argument (Arg_Index) not in "check" | "ignore"
                  then
                     Put_Line (Standard_Error,
                       "Fatal error: -assertions must be followed by check " &
                       "or ignore.");
                     Total_Errors := Total_Errors + 1;
                     Usage_Errors := Usage_Errors + 1;
                     return;  --  quit now  --
                  end if;
                  --  The value was used before the files were read

               elsif Command_Arg = "-all-ai-uses" then
                  null;  --  Was used before the files were read

               elsif PSC.Ada_Issues.Is_Flag (Command_Arg) then
                  declare
                     Is_Valid : Boolean := False;
                  begin
                     Arg_Index := Arg_Index + 1;
                     if Arg_Index <= Arg_Count then
                        --  Was used before the files were read
                        PSC.Ada_Issues.Set_Flag
                          (Command_Arg, Argument (Arg_Index), Is_Valid);
                     end if;
                     if not Is_Valid then
                        Put_Line (Standard_Error,
                          "Fatal error: " & Command_Arg & " must be followed "
                          & "by "
                          & PSC.Ada_Issues.Expected_Value (Command_Arg) & ".");
                        Total_Errors := Total_Errors + 1;
                        Usage_Errors := Usage_Errors + 1;
                        return;  --  quit now  --
                     end if;
                  end;

               elsif Command_Arg = "-fold-case" then
                  Fold_Case := True;
               elsif Command_Arg = "-compiling" then
                  Interpreter.Is_Compiling := True;

               elsif Is_Command_Flag (Command_Arg) then
                  --  Rest of line is a command, which is executed
                  --  by the caller after analysis.
                  Command_Index := Arg_Index;

                  --  We have used up all of the arguments
                  Arg_Index := Arg_Count;
               else
                  Put_Line (Standard_Error,
                    "Fatal error: Flag " & Command_Arg & " not understood.");
                  Total_Errors := Total_Errors + 1;
                  Usage_Errors := Usage_Errors + 1;
                  return;  --  quit now  --
               end if;
            else
               if Echo_Input
                 or else PSC.Trees.Semantics.List_Routine_Instructions
               then
                  --  Produce a listing
                  Parse_Explicit
                    (Command_Arg, Listing_Name => Command_Arg & ".lst");
               else
                  --  No listing desired
                  Parse_Explicit (Command_Arg);
               end if;
               if Command_Arg'Length > 4
                 and then Lower (Command_Arg
                   (Command_Arg'Last - 3 .. Command_Arg'Last)) = ".adb"
               then
                  Main_File := Strings.String_Lookup (Command_Arg);
               end if;
               --  Remember if any syntax errors
               Syntax_Errors := Total_Errors;
            end if;

            Arg_Index := Arg_Index + 1;
         end;
      end loop;

      if Arg_Count > 0 and then Unrepaired_Errors = 0
        and then Usage_Errors = 0
      then
         --  Look for the other units that are needed
         declare
            Search_Errors : Natural;
         begin
            Search_Directories (Search_Errors);
            Syntax_Errors := Total_Errors;
            Total_Errors := Total_Errors + Search_Errors;
            Unrepaired_Errors := Unrepaired_Errors + Search_Errors;
         end;
      end if;

      if Syntax_Errors > 0 then
         New_Line;
         Put (Standard_Error, Integer'Image (Syntax_Errors));
         Put_Line (Standard_Error, " total syntax errors found");
      end if;
   end Parse_Files;

   procedure Parse_Analyze_And_Interpret_All
     (Parsers : Parser_Array; Strict_Ada_Parser : Natural := 0) is
   --  Main driver for the ParaSail family of interpreters:
   --  1) Handle the command line, and/or interactive input of file names,
   --     and parse all of the source files.
   --  2) If there were no errors, analyze all modules in the library.
   --     If "-command <op> <args>" was given, execute that command;
   --     otherwise prompt for commands and execute them.
   --  3) Shut down the thread servers, and set the exit status.
      Total_Errors  : Natural;
      Command_Given : Boolean;
      Command_Index : Natural;
      Usage_Errors  : Natural;
      Unrepaired_Errors : Natural;
      Main_File     : Strings.U_String;
      Used_Strict_Ada : Boolean;

      Runs_Main     : Boolean := False;
      --  True if the main procedure of Main_File is to be executed

      function Main_Procedure return String is
        (if Strings."=" (Main_File, Strings.Null_U_String) then ""
         else PSC.Trees.Semantics.Library_Units.Main_Procedure
                (Strings.To_String (Main_File)));
      --  Return the name of the procedure to execute if none is given
   begin
      if Strict_Ada_Parser > 0 then
         Note_Attribute_Spellings;
      end if;

      --  1) Parse all of the files
      Parse_Files
        (Total_Errors, Command_Given, Command_Index, Usage_Errors,
         Unrepaired_Errors,
         Main_File, Used_Strict_Ada, Parsers, Strict_Ada_Parser);

      --  Failures detected at run time are exceptions in Ada
      PSC.Interpreter.Strict_Ada_Checks := Used_Strict_Ada;

      if Total_Errors > 0 and then Unrepaired_Errors = 0
        and then Usage_Errors = 0
      then
         --  Look for semantic errors as well, but execute nothing
         PSC.Trees.Semantics.Num_Syntax_Errors := Total_Errors;
         Total_Errors := 0;
      end if;

      --  What follows "-run" is for the program, if there is a ".adb" file.
      --  What follows "-command" starts with the name of an operation.
      Runs_Main := Command_Index > 0
        and then
          (Command_Index = Argument_Count
             or else
               (Argument (Command_Index) = "-run"
                  and then Strings."/=" (Main_File, Strings.Null_U_String)));

      if Total_Errors = 0 and then PSC.Trees.Semantics.Num_Syntax_Errors = 0
        and then Runs_Main and then Main_Procedure = ""
      then
         --  Nothing says what to execute
         Put_Line (Standard_Error, "Error: " &
           (if Command_Index = Argument_Count
            then Argument (Command_Index) else "-command") &
           (if Strings."=" (Main_File, Strings.Null_U_String)
            then " must be followed by the name of an operation, unless "
              & "a "".adb"" file is given"
            else " must be followed by the name of an operation, because "
              & Strings.To_String (Main_File)
              & " has no library-level procedure without parameters"));
         Total_Errors := 1;
         Usage_Errors := 1;
      end if;

      --  2a) If a command was given, analyze and execute it.
      --      Analyze shuts down the thread servers when done.
      if Command_Index > 0 and then Total_Errors = 0 then
         declare
            use PSC.Strings;
            Offset : constant Natural :=
              Command_Index - (if Runs_Main then 1 else 0);
            Command : U_String_Array (1 .. Argument_Count - Offset);
         begin
            for I in Command'Range loop
               Command (I) := String_Lookup
                 (if I = 1 and then Runs_Main then Main_Procedure
                  else Argument (I + Offset));
            end loop;
            if not Runs_Main then
               if Used_Strict_Ada then
                  --  Case does not matter in the name of the operation
                  Command (1) :=
                    String_Lookup (Fold_Name (To_String (Command (1))));
               end if;
            end if;

            Total_Errors := PSC.Trees.Semantics.Analyze (Command);
         end;
      end if;

      --  2b) If no command was given, analyze and prompt for commands.
      --  3) In case of errors, shut down the thread servers.
      begin
         if Total_Errors = 0 then
            if not Command_Given then
               Put_Line ("---- Beginning semantic analysis ----");
               Total_Errors := PSC.Trees.Semantics.Analyze;
            end if;
         else
            --  In case of errors we need to stop the execution of the task
            --  Server_Creator (see psc-interpreter.adb) because otherwise,
            --  given that it is a library-level task, the interpreter cannot
            --  terminate its execution. In order to do it we first invoke
            --  Start_Up to allow the Server_Creator to pass to its next stage
            --  and then we shut down all the tasks of the runtime.

            PSC.Interpreter.Start_Up_Thread_Servers;
            PSC.Interpreter.Shut_Down_Thread_Servers (Total_Errors);

            Put_Line ("---- All done ----");
            New_Line;
         end if;

      exception
         when E : others =>
            Put_Line
              (Current_Error,
               "Internal error: Unhandled exception " &
               Ada.Exceptions.Exception_Information (E));
            New_Line;

            --  Start them if necessary
            PSC.Interpreter.Start_Up_Thread_Servers;

            --  Shut down thread servers
            if Total_Errors < Natural'Last then
               --  Already shut down if Total_Errors = Natural'Last.
               PSC.Interpreter.Shut_Down_Thread_Servers (Total_Errors + 1);
            end if;

            raise;
      end;

      --  4) Set the exit status if there were any errors.
      --     Otherwise leave it alone, in case the program set it.
      declare
         use Ada.Command_Line;
      begin
         if Usage_Errors > 0 then
            Set_Exit_Status (Exit_Usage_Errors);
         elsif Total_Errors = Natural'Last then
            --  Execution was terminated by the user
            Set_Exit_Status (Exit_Run_Time_Errors);
         elsif Total_Errors > 0 then
            Set_Exit_Status (Exit_Compile_Time_Errors);
         elsif PSC.Trees.Semantics.Num_Command_Errors > 0 then
            Set_Exit_Status (Exit_Usage_Errors);
         elsif PSC.Messages.Number_Of_Run_Time_Errors > 0 then
            Set_Exit_Status (Exit_Run_Time_Errors);
         end if;
      end;
   end Parse_Analyze_And_Interpret_All;

end PSC.Syntax;
