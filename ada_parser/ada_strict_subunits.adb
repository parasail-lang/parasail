------------------------------------------------------------------------------
--                          S T R I C T   A D A                             --
--                                                                          --
--                     Copyright (C) 2012-2026, AdaCore                     --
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
------------------------------------------------------------------------------

with Ada.Characters.Handling;
with Ada.Command_Line;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Vectors;
with Ada.Directories;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada_Strict_Lex_DFA;
with Ada_Strict_Lex_IO;
with PSC.Strings;
with PSC.Syntax;

package body Ada_Strict_Subunits is

   use Ada.Strings.Unbounded;

   function Lower (S : String) return String
     renames Ada.Characters.Handling.To_Lower;

   type String_Ptr is access String;

   type Marker_Info is record
      Kind : Marker_Kind := Position_Marker;
      Name : Unbounded_String;  --  file name, or name of library unit
      Line, Col : Natural := 0;
   end record;

   package Marker_Vectors is new Ada.Containers.Vectors
     (Positive, Marker_Info);
   Markers : Marker_Vectors.Vector;

   type Subunit_Info is record
      File : Unbounded_String;
      Text : String_Ptr;
      Context_First, Context_Last : Natural := 0;
      --  The context clause
      Body_First, Body_Last : Natural := 0;
      --  What follows "is", without the last semicolon
   end record;

   package Subunit_Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (String, Subunit_Info);
   Subunits : Subunit_Maps.Map;
   --  Indexed by the full name in lower case

   package Text_Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (String, String_Ptr);
   Texts : Text_Maps.Map;
   --  The files that have been read

   Command_Line_Is_Scanned : Boolean := False;

   Merged : Unbounded_String;
   Next : Positive := 1;
   --  The text for the lexer, and the index of its next character

   -------------- Tokens --------------

   type Token_Kind is (Word, Text_Literal, Symbol, End_Of_Text);

   type Token is record
      Kind : Token_Kind := End_Of_Text;
      First, Last : Natural := 0;
   end record;

   function Next_Token (Text : String; After : Token) return Token is
   --  Return the token that follows After
      I : Positive := (if After.Last = 0 then Text'First else After.Last + 1);
   begin
      while I <= Text'Last loop
         if Text (I) = '-' and then I < Text'Last and then Text (I + 1) = '-'
         then
            while I <= Text'Last and then Text (I) /= ASCII.LF loop
               I := I + 1;
            end loop;
         elsif Text (I) in '"' | '%' then
            declare
               First : constant Positive := I;
            begin
               loop
                  I := I + 1;
                  exit when I > Text'Last
                    or else Text (I) in ASCII.LF
                    or else Text (I) = Text (First);
               end loop;
               return (Text_Literal, First, Natural'Min (I, Text'Last));
            end;
         elsif Text (I) = ''' and then I + 2 <= Text'Last
           and then Text (I + 2) = '''
           and then not
             (After.Kind = Word or else
              (After.Kind = Symbol and then Text (After.Last) in ')' | ']'))
         then
            return (Text_Literal, I, I + 2);
         elsif Ada.Characters.Handling.Is_Alphanumeric (Text (I)) then
            declare
               First : constant Positive := I;
            begin
               while I <= Text'Last
                 and then (Ada.Characters.Handling.Is_Alphanumeric (Text (I))
                             or else Text (I) = '_')
               loop
                  I := I + 1;
               end loop;
               return (Word, First, I - 1);
            end;
         elsif Text (I) <= ' ' then
            I := I + 1;
         else
            return (Symbol, I, I);
         end if;
      end loop;
      return (End_Of_Text, Text'Last + 1, Text'Last + 1);
   end Next_Token;

   -------------- Files --------------

   function Read (File : String) return String_Ptr is
   --  Return the text of a file, with one line feed after each line
      use Ada.Streams.Stream_IO;
      Position : constant Text_Maps.Cursor := Texts.Find (File);
      F : File_Type;
      Result : String_Ptr;
      Last : Natural := 0;
   begin
      if Text_Maps.Has_Element (Position) then
         return Text_Maps.Element (Position);
      end if;
      Open (F, In_File, File);
      Result := new String (1 .. Natural (Size (F)));
      String'Read (Stream (F), Result.all);
      Close (F);
      for I in Result'Range loop
         if Result (I) = ASCII.CR
           and then I < Result'Last and then Result (I + 1) = ASCII.LF
         then
            null;
         else
            Last := Last + 1;
            Result (Last) :=
              (if Result (I) = ASCII.CR then ASCII.LF else Result (I));
         end if;
      end loop;
      Result := new String'(Result (1 .. Last));
      Texts.Insert (File, Result);
      return Result;
   end Read;

   function Has_Separate (Text : String) return Boolean is
     (Ada.Strings.Fixed.Index (Lower (Text), "separate") > 0);

   -------------- Markers --------------

   function Image (N : Positive) return String is
     (Ada.Strings.Fixed.Trim (Positive'Image (N), Ada.Strings.Left));

   procedure Add_Marker (Info : Marker_Info) is
   begin
      Markers.Append (Info);
      Append (Merged, "$$" & Image (Markers.Last_Index) & "$$");
   end Add_Marker;

   procedure Add_Position (File : String; Text : String; Index : Positive) is
   --  Say that what follows comes from Text (Index)
      Line : Natural := 1;
      Col : Natural := 0;
   begin
      for I in Text'First .. Index - 1 loop
         if Text (I) = ASCII.LF then
            Line := Line + 1;
            Col := 0;
         else
            Col := Col + 1;
         end if;
      end loop;
      Add_Marker
        ((Position_Marker, To_Unbounded_String (File), Line, Col));
   end Add_Position;

   function Element (Marker : String) return Marker_Info is
     (Markers (Positive'Value (Marker (Marker'First + 2 .. Marker'Last - 2))));

   function Kind_Of (Marker : String) return Marker_Kind is
     (Element (Marker).Kind);

   function Name_Of (Marker : String) return String is
     (To_String (Element (Marker).Name));

   procedure Set_Position (Marker : String) is
      Info : constant Marker_Info := Element (Marker);
   begin
      PSC.Syntax.Cur_File :=
        PSC.Strings.String_Lookup (To_String (Info.Name));
      PSC.Syntax.Lines := Info.Line;
      PSC.Syntax.Char_Count := Info.Col;
      PSC.Syntax.Col_Count := Info.Col;
   end Set_Position;

   -------------- Scanning --------------

   procedure Scan (File : String; Text : String_Ptr; Merge : Boolean);
   --  Go through the library items of a file.  Note its subunits, and if
   --  Merge is True, add the rest to Merged, with each stub replaced.

   procedure Merge_Subunit
     (Name : String; File : String; Found : out Boolean);
   --  Add the body of the subunit with the given full name to Merged.
   --  File has the stub.

   procedure Merge_Region
     (File : String; Text : String_Ptr; First, Last : Natural;
      Unit_Name : String);
   --  Add Text (First .. Last), a part of the given compilation unit, to
   --  Merged, with each stub replaced

   procedure Scan_Command_Line is
   begin
      if not Command_Line_Is_Scanned then
         Command_Line_Is_Scanned := True;
         for I in 1 .. Ada.Command_Line.Argument_Count loop
            declare
               Arg : constant String := Ada.Command_Line.Argument (I);
               Suffix : constant String :=
                 (if Arg'Length = 0 or else Arg (Arg'First) = '-' then ""
                  else Lower (Ada.Directories.Extension (Arg)));
            begin
               exit when Lower (Arg) in "-command" | "-run";
               if Suffix in "ads" | "adb" | "ada" | "a" | "am" | "au" | "dep"
                 and then Ada.Directories.Exists (Arg)
                 and then Has_Separate (Read (Arg).all)
               then
                  Scan (Arg, Read (Arg), Merge => False);
               end if;
            exception
               when Ada.Directories.Name_Error => null;
            end;
         end loop;
      end if;
   end Scan_Command_Line;

   procedure Find_File (Name : String; File : String) is
   --  Look for the file of a subunit and scan it
      Base : String := Name & ".adb";

      function Try (Directory : String) return Boolean is
         Path : constant String :=
           (if Directory = "" then Base
            elsif Directory (Directory'Last) = '/' then Directory & Base
            else Directory & "/" & Base);
      begin
         if not Ada.Directories.Exists (Path) then
            return False;
         end if;
         Scan (Path, Read (Path), Merge => False);
         return Subunits.Contains (Name);
      end Try;

      Slash : constant Natural :=
        Ada.Strings.Fixed.Index (File, "/", Ada.Strings.Backward);
   begin
      for C of Base (1 .. Name'Length) loop
         if C = '.' then
            C := '-';
         end if;
      end loop;
      if Try (File (File'First .. Slash)) then
         return;
      end if;
      for I in 1 .. Ada.Command_Line.Argument_Count loop
         declare
            Arg : constant String := Ada.Command_Line.Argument (I);
         begin
            exit when Lower (Arg) in "-command" | "-run";
            if Arg = "-I" and then I < Ada.Command_Line.Argument_Count then
               exit when Try (Ada.Command_Line.Argument (I + 1));
            elsif Arg'Length > 2
              and then Arg (Arg'First .. Arg'First + 1) = "-I"
            then
               exit when Try (Arg (Arg'First + 2 .. Arg'Last));
            end if;
         end;
      end loop;
   end Find_File;

   type Unit_End_Scanner is record
      Depth, Parens : Natural := 0;
      Awaiting_Begin : Unbounded_String;
      --  For each construct that has been opened, 'B' if it is a body or
      --  block whose "begin" has not been seen yet, else '-'
      In_Header : Boolean := False;
      --  After "procedure", "package" and so on, before "is" or ';'
      In_Generic : Boolean := False;
      Previous : Unbounded_String;
      --  The last token, in lower case
      Header_Name : Unbounded_String;
      First_Name : Unbounded_String;
      --  The name after the last (or first) "procedure" and so on
      First_Is : Natural := 0;
      --  The position of the last character of the first "is" of a header
   end record;
   --  This finds out where a library item ends without a parser

   procedure Advance
     (Scanner : in out Unit_End_Scanner; Text : String; T : Token;
      Is_End : out Boolean)
   --  Take note of a token.  Is_End is set to True after the semicolon that
   --  ends a library item.
   is
      Tok : constant String := Lower (Text (T.First .. T.Last));
      Prev : constant String := To_String (Scanner.Previous);
      Following : constant Token := Next_Token (Text, T);
      Next_Tok : constant String :=
        (if Following.Kind = End_Of_Text then ""
         else Lower (Text (Following.First .. Following.Last)));

      procedure Push (Is_Body : Boolean) is
      begin
         Scanner.Depth := Scanner.Depth + 1;
         Append (Scanner.Awaiting_Begin, (if Is_Body then 'B' else '-'));
      end Push;
   begin
      Is_End := False;
      if T.Kind = Symbol then
         case Text (T.First) is
            when '(' | '[' =>
               Scanner.Parens := Scanner.Parens + 1;
            when ')' | ']' =>
               if Scanner.Parens > 0 then
                  Scanner.Parens := Scanner.Parens - 1;
               end if;
            when ';' =>
               if Scanner.Parens = 0 then
                  Scanner.In_Header := False;
                  Is_End := Scanner.Depth = 0 and then not Scanner.In_Generic;
               end if;
            when others => null;
         end case;
      elsif T.Kind = Word and then Prev /= "'" then
         if Tok in "procedure" | "function" | "package" | "task"
           | "protected" | "entry"
         then
            if Prev /= "with" and then Prev /= "access"
              and then Prev /= "use" and then Scanner.Parens = 0
              and then not (Tok = "protected" and then
                              Next_Tok in "procedure" | "function")
            then
               Scanner.In_Header := True;
               Scanner.In_Generic := False;
               Scanner.Header_Name := Null_Unbounded_String;
            end if;
         elsif Scanner.In_Header and then Tok not in "body" | "type"
           and then Length (Scanner.Header_Name) = 0
         then
            Scanner.Header_Name := To_Unbounded_String (Tok);
            if Length (Scanner.First_Name) = 0 then
               Scanner.First_Name := Scanner.Header_Name;
            end if;
         elsif Scanner.Parens = 0 then
            if Tok = "generic" then
               Scanner.In_Generic := True;
            elsif Tok = "is" and then Scanner.In_Header then
               Scanner.In_Header := False;
               if Scanner.First_Is = 0 then
                  Scanner.First_Is := T.Last;
               end if;
               if Next_Tok not in "new" | "separate" | "abstract" | "null"
                 | "(" | "<"
               then
                  Push (Is_Body => True);
               end if;
            elsif Tok = "end" then
               if Scanner.Depth > 0 then
                  Scanner.Depth := Scanner.Depth - 1;
                  Head (Scanner.Awaiting_Begin, Scanner.Depth);
               end if;
            elsif Tok = "begin" then
               if Scanner.Depth > 0
                 and then Element (Scanner.Awaiting_Begin, Scanner.Depth) = 'B'
               then
                  Replace_Element
                    (Scanner.Awaiting_Begin, Scanner.Depth, '-');
               else
                  Push (Is_Body => False);
               end if;
            elsif Tok = "declare" then
               Push (Is_Body => True);
            elsif (Tok in "if" | "case" | "loop" | "select" | "do"
                     and then Prev /= "end")
              or else (Tok = "record" and then Prev not in "end" | "null")
            then
               Push (Is_Body => False);
            end if;
         end if;
      end if;
      Scanner.Previous := To_Unbounded_String (Tok);
   end Advance;

   procedure Copy (Text : String; First, Last : Natural) is
   begin
      if First <= Last then
         Append (Merged, Text (First .. Last));
      end if;
   end Copy;

   procedure Merge_Region
     (File : String; Text : String_Ptr; First, Last : Natural;
      Unit_Name : String)
   is
      T : Token := (Symbol, First - 1, First - 1);
      Copied : Natural := First - 1;
      Scanner : Unit_End_Scanner;
      Is_End, Found : Boolean;
      Last_Is : Natural := 0;
      --  The place of the last "is"

      function End_Of_Aspects (After : Token) return Natural is
      --  Return the place before the semicolon that ends the aspects after
      --  "separate", or 0 if there are none
         Next : Token := Next_Token (Text.all, After);
         Parens : Integer := 0;
      begin
         if Next.Kind /= Word
           or else Lower (Text (Next.First .. Next.Last)) /= "with"
         then
            return 0;
         end if;
         loop
            Next := Next_Token (Text.all, Next);
            if Next.Kind = End_Of_Text or else Next.First > Last then
               return 0;
            elsif Next.Kind = Symbol then
               case Text (Next.First) is
                  when '(' | '[' => Parens := Parens + 1;
                  when ')' | ']' => Parens := Parens - 1;
                  when ';' =>
                     if Parens <= 0 then
                        return Next.First - 1;
                     end if;
                  when others => null;
               end case;
            end if;
         end loop;
      end End_Of_Aspects;
   begin
      loop
         T := Next_Token (Text.all, T);
         exit when T.Kind = End_Of_Text or else T.First > Last;
         if T.Kind = Word
           and then Lower (Text (T.First .. T.Last)) = "separate"
           and then To_String (Scanner.Previous) = "is"
         then
            Merge_Subunit_Text : declare
               Name : constant String :=
                 Unit_Name & "." & To_String (Scanner.Header_Name);
               Aspects_Last : constant Natural := End_Of_Aspects (T);
               Old_Merged : constant Unbounded_String :=
                 (if Aspects_Last = 0 then Null_Unbounded_String else Merged);
            begin
               if Aspects_Last > 0 then
                  --  The aspects belong before the "is" of a body
                  Copy (Text.all, Copied + 1, Last_Is - 1);
                  Add_Position (File, Text.all, T.Last + 1);
                  Copy (Text.all, T.Last + 1, Aspects_Last);
                  Append (Merged, " ");
                  Add_Position (File, Text.all, Last_Is);
                  Append (Merged, "is ");
               else
                  Copy (Text.all, Copied + 1, T.First - 1);
                  Copied := T.First - 1;
               end if;
               Merge_Subunit (Name, File, Found);
               if Found and then Aspects_Last > 0 then
                  Copied := Aspects_Last;
                  Add_Position (File, Text.all, Aspects_Last + 1);
               elsif Aspects_Last > 0 then
                  Merged := Old_Merged;
               elsif Found then
                  --  Go on after "separate"
                  Copied := T.Last;
                  Add_Position (File, Text.all, T.Last + 1);
               end if;
            end Merge_Subunit_Text;
         end if;
         if T.Kind = Word and then Lower (Text (T.First .. T.Last)) = "is" then
            Last_Is := T.First;
         end if;
         Advance (Scanner, Text.all, T, Is_End);
      end loop;
      Copy (Text.all, Copied + 1, Last);
   end Merge_Region;

   procedure Merge_Context
     (File, Text : String; First, Last : Natural)
   --  Add markers for the names in a context clause
   is
      T : Token := (Symbol, First - 1, First - 1);
      Kind : Marker_Kind := Position_Marker;
      Name : Unbounded_String;
      Start : Positive := 1;
      --  Where the name starts
   begin
      loop
         T := Next_Token (Text, T);
         exit when T.Kind = End_Of_Text or else T.First > Last;
         declare
            Tok : constant String := Text (T.First .. T.Last);
         begin
            if Lower (Tok) = "with" then
               Kind := With_Marker;
            elsif Lower (Tok) = "use" then
               Kind := Use_Marker;
            elsif Lower (Tok) in "type" | "pragma" then
               Kind := Position_Marker;
            elsif Tok in "," | ";" then
               if Kind /= Position_Marker and then Length (Name) > 0 then
                  Add_Position (File, Text, Start);
                  Add_Marker ((Kind, Name, 0, 0));
               end if;
               Name := Null_Unbounded_String;
               if Tok = ";" then
                  Kind := Position_Marker;
               end if;
            elsif T.Kind = Word or else Tok = "." then
               if Length (Name) = 0 then
                  Start := T.First;
               end if;
               Append (Name, Tok);
            end if;
         end;
      end loop;
   end Merge_Context;

   procedure Merge_Subunit
     (Name : String; File : String; Found : out Boolean) is
   begin
      Scan_Command_Line;
      if not Subunits.Contains (Name) then
         Find_File (Name, File);
      end if;
      Found := Subunits.Contains (Name);
      if Found then
         declare
            Info : constant Subunit_Info := Subunits (Name);
            Where : constant String := To_String (Info.File);
         begin
            Append (Merged, " ");
            Merge_Context
              (Where, Info.Text.all, Info.Context_First, Info.Context_Last);
            Add_Position (Where, Info.Text.all, Info.Body_First);
            Merge_Region (Where, Info.Text, Info.Body_First, Info.Body_Last,
                          Unit_Name => Name);
         end;
      end if;
   end Merge_Subunit;

   procedure Scan (File : String; Text : String_Ptr; Merge : Boolean) is
      T : Token;
      Item_First : Positive;
      --  Start of the context clause
      Unit_First : Positive := 1;
      Parent : Unbounded_String;
      Is_End : Boolean;

      function Is_Word (S : String) return Boolean is
        (T.Kind = Word and then Lower (Text (T.First .. T.Last)) = S);

      function Is_Symbol (C : Character) return Boolean is
        (T.Kind = Symbol and then Text (T.First) = C);
   begin
      Item_First := Text'First;
      loop
         --  Skip the context clause
         T := Next_Token (Text.all, T);
         while Is_Word ("with") or else Is_Word ("use")
           or else Is_Word ("pragma") or else Is_Word ("limited")
           or else (Is_Word ("private")
                    and then Lower (Text (Next_Token (Text.all, T).First ..
                      Next_Token (Text.all, T).Last)) = "with")
         loop
            while T.Kind /= End_Of_Text and then not Is_Symbol (';') loop
               T := Next_Token (Text.all, T);
            end loop;
            T := Next_Token (Text.all, T);
         end loop;
         if T.Kind = End_Of_Text then
            --  There might be pragmas for the last unit
            if Merge then
               Copy (Text.all, Item_First, Text'Last);
            end if;
            exit;
         end if;

         Unit_First := T.First;
         if Is_Word ("separate") then
            Parent := Null_Unbounded_String;
            loop
               T := Next_Token (Text.all, T);
               exit when T.Kind = End_Of_Text or else Is_Symbol (')');
               if not Is_Symbol ('(') then
                  Append (Parent, Lower (Text (T.First .. T.Last)));
               end if;
            end loop;
            declare
               Scanner : Unit_End_Scanner;
            begin
               loop
                  T := Next_Token (Text.all, T);
                  exit when T.Kind = End_Of_Text;
                  Advance (Scanner, Text.all, T, Is_End);
                  exit when Is_End;
               end loop;
               if Length (Scanner.First_Name) = 0 then
                  null;
               elsif Scanner.First_Is > 0 then
                  Subunits.Include
                    (To_String (Parent) & "."
                       & To_String (Scanner.First_Name),
                     (File => To_Unbounded_String (File),
                      Text => Text,
                      Context_First => Item_First,
                      Context_Last => Unit_First - 1,
                      Body_First => Scanner.First_Is + 1,
                      Body_Last => T.First - 1));
               end if;
            end;
            if Merge and then T.Kind /= End_Of_Text then
               Add_Position (File, Text.all, T.Last + 1);
            end if;
         else
            declare
               Scanner : Unit_End_Scanner;
               Name : Unbounded_String;
               Follows : Token;
            begin
               loop
                  exit when T.Kind = End_Of_Text;
                  Advance (Scanner, Text.all, T, Is_End);
                  if Length (Scanner.Header_Name) > 0
                    and then Length (Name) = 0
                  then
                     --  Get the full name
                     Name := Scanner.Header_Name;
                     Follows := T;
                     loop
                        Follows := Next_Token (Text.all, Follows);
                        exit when Follows.Kind = End_Of_Text
                          or else Text (Follows.First) /= '.';
                        Follows := Next_Token (Text.all, Follows);
                        exit when Follows.Kind = End_Of_Text;
                        Append (Name, "." & Lower
                          (Text (Follows.First .. Follows.Last)));
                     end loop;
                  end if;
                  exit when Is_End;
                  T := Next_Token (Text.all, T);
               end loop;
               if Merge then
                  Copy (Text.all, Item_First, Unit_First - 1);
                  Merge_Region
                    (File, Text, Unit_First,
                     Natural'Min (T.Last, Text'Last), To_String (Name));
               end if;
            end;
         end if;
         exit when T.Kind = End_Of_Text;
         Item_First := T.Last + 1;
      end loop;
      if Merge then
         Append (Merged, ASCII.LF);
      end if;
   end Scan;

   -------------- Input for the lexer --------------

   procedure Read_Merged
     (Buf : out Ada_Strict_Lex_DFA.Unbounded_Character_Array;
      Result : out Integer; Max_Size : Integer) is
   begin
      Result := 0;
      while Result < Max_Size and then Next <= Length (Merged) loop
         Buf (Buf'First + Result) := Element (Merged, Next);
         Next := Next + 1;
         Result := Result + 1;
      end loop;
      if Next > Length (Merged) then
         Ada_Strict_Lex_IO.YY_EOF_Has_Been_Seen := True;
      end if;
   end Read_Merged;

   procedure Open_Input (File : String) is
      Is_Merged : Boolean := False;
   begin
      --  Read the subunits first: opening a file twice at the same time
      --  would give two file objects that share a position
      if Ada.Directories.Exists (File)
        and then Has_Separate (Read (File).all)
      then
         Merged := Null_Unbounded_String;
         Next := 1;
         Scan (File, Read (File), Merge => True);
         Is_Merged := True;
      end if;
      Ada_Strict_Lex_IO.Open_Input (File);
      Ada_Strict_Lex_IO.YY_INPUT :=
        (if Is_Merged then Read_Merged'Access
         else Ada_Strict_Lex_IO.YY_INPUT_Default'Access);
   end Open_Input;

   procedure Close_Input is
   begin
      Ada_Strict_Lex_IO.Close_Input;
   end Close_Input;

end Ada_Strict_Subunits;
