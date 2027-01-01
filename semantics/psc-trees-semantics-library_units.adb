------------------------------------------------------------------------------
--                              P A R A S A I L                             --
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
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Directories;
with Ada.Strings.Unbounded;

with PSC.Languages;
with PSC.Spelling;
with PSC.Symbols;
with PSC.Trees.Identifier;
with PSC.Trees.Module;
with PSC.Trees.Operation;

package body PSC.Trees.Semantics.Library_Units is

   use type Ada.Containers.Count_Type;

   --  Names are kept as lists of lower-case components.  Comparing names
   --  without regard to case is right for the Ada-like languages, and
   --  for the others it can only make us take a unit we did not need.

   package Name_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);
   subtype Name_Type is Name_Vectors.Vector;
   use type Name_Vectors.Vector;

   package Name_Lists is
     new Ada.Containers.Vectors (Positive, Name_Type);

   package Id_Sets is new Ada.Containers.Indefinite_Ordered_Sets (String);

   Star : constant String := "*";

   type Unit_Info is record
      Unit : Optional_Tree;
      Is_Interface_Like : Boolean := False;
      Is_Module : Boolean := False;
      Lang : Languages.Language_Enum := Languages.ParaSail;
      Origin : Unit_Origin := Explicit_File;
      Is_Standard_Library : Boolean := False;
      Is_Strict_Ada : Boolean := False;
      File : Strings.U_String;
      Dir_Index : Natural := 0;
      Name : Name_Type;
      Display_Name : Strings.U_String;
      --  The full name as written, for messages
      Imports : Name_Lists.Vector;
      --  The import (or "with") clauses given in the source
      Ids : Id_Sets.Set;
      --  The identifiers that appear in the unit
      Eligible : Boolean := False;
      --  Not hidden by a unit with the same full name
      Needed : Boolean := False;
      Taken : Boolean := False;
      Visited : Boolean := False;
      --  Take_Bodies_Needed_By has been called for this declaration
   end record;

   package Unit_Vectors is new Ada.Containers.Vectors (Positive, Unit_Info);

   Units : Unit_Vectors.Vector;

   package Index_Vectors is new Ada.Containers.Vectors (Positive, Positive);
   use type Index_Vectors.Vector;

   package Simple_Name_Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (String, Index_Vectors.Vector);
   By_Simple_Name : Simple_Name_Maps.Map;
   --  For each lower-case simple name, the units with that simple name

   Current_Origin : Unit_Origin := Explicit_File;
   Current_File : Strings.U_String;
   Current_Dir_Index : Natural := 0;
   Current_Is_Stdlib : Boolean := False;
   Current_Is_Strict_Ada : Boolean := False;

   Pending_Ids : Id_Sets.Set;
   --  Identifiers seen since the last unit was added.  The parser makes
   --  a unit's tree only once it has seen all of it, so these belong to
   --  the next unit added.

   function Lower (S : String) return String
     renames Ada.Characters.Handling.To_Lower;

   procedure Record_Id (Str : Strings.U_String);
   --  Called for each identifier tree made, while recording

   procedure Record_Id (Str : Strings.U_String) is
   begin
      Pending_Ids.Include (Lower (Strings.To_String (Str)));
   end Record_Id;

   function To_Name (Name_Tree : Optional_Tree) return Name_Type;
   --  Return the lower-case components of the given name, or an empty
   --  vector if it is not a name.

   function To_Name (Name_Tree : Optional_Tree) return Name_Type is
      Result : Name_Type;
   begin
      if Is_Null (Name_Tree) then
         return Result;
      end if;
      for S of Symbols.Name_Strings (Name_Tree) loop
         Result.Append (Lower (Strings.To_String (S)));
      end loop;
      return Result;
   exception
      when others =>
         --  Not a simple or qualified name
         return Name_Vectors.Empty_Vector;
   end To_Name;

   function Image (Name : Name_Type) return String;
   --  Return the name with "::" (or ".") between its components

   function Display_Image (Name_Tree : Optional_Tree) return String;
   --  Return the given name as written, or "" if it is not a name

   function Image (Name : Name_Type) return String is
      use Ada.Strings.Unbounded;
      Result : Unbounded_String;
   begin
      for I in 1 .. Natural (Name.Length) loop
         if I > 1 then
            Append (Result, Languages.Module_Name_Separator);
         end if;
         Append (Result, Name (I));
      end loop;
      return To_String (Result);
   end Image;

   function Display_Image (Name_Tree : Optional_Tree) return String is
      Name : Name_Type;
   begin
      if Not_Null (Name_Tree) then
         for S of Symbols.Name_Strings (Name_Tree) loop
            Name.Append (Strings.To_String (S));
         end loop;
      end if;
      return Image (Name);
   exception
      when others =>
         return "";
   end Display_Image;

   function Is_Prefix (Prefix, Name : Name_Type) return Boolean;
   --  Return True if Prefix is a (not necessarily proper) prefix of Name

   function Is_Prefix (Prefix, Name : Name_Type) return Boolean is
   begin
      if Prefix.Length > Name.Length then
         return False;
      end if;
      for I in 1 .. Natural (Prefix.Length) loop
         if Prefix (I) /= Name (I) then
            return False;
         end if;
      end loop;
      return True;
   end Is_Prefix;

   function Included_In_Import (Name, Import : Name_Type) return Boolean;
   --  Return True if a unit with the given name is covered by the import
   --  clause, using the same rule as Symbols.Symbol_Included_In_Import:
   --  the name is a prefix of the import, or the import ends in "*" and
   --  what comes before the "*" is a prefix of the name.

   function Included_In_Import (Name, Import : Name_Type) return Boolean is
   begin
      for I in 1 .. Natural (Name.Length) loop
         if I > Natural (Import.Length) then
            return False;
         elsif Import (I) = Star then
            return True;
         elsif Import (I) /= Name (I) then
            return False;
         end if;
      end loop;
      return True;
   end Included_In_Import;

   ----------------
   -- Set_Origin --
   ----------------

   procedure Set_Origin
     (Origin : Unit_Origin;
      File : String := "";
      Dir_Index : Natural := 0;
      Is_Standard_Library : Boolean := False;
      Is_Strict_Ada : Boolean := False) is
   begin
      Current_Origin := Origin;
      Current_File := Strings.String_Lookup (File);
      Current_Dir_Index := Dir_Index;
      Current_Is_Stdlib := Is_Standard_Library;
      Current_Is_Strict_Ada := Is_Strict_Ada;
      Pending_Ids.Clear;
      Identifier.Make_Hook := Record_Id'Access;
   end Set_Origin;

   --------------
   -- Add_Unit --
   --------------

   procedure Add_Unit (Unit : Optional_Tree; Is_Interface_Like : Boolean) is
      Info : Unit_Info;
      Item : Tree'Class renames Tree_Ptr_Of (Unit).all;
      Import_Clauses : Lists.List;
   begin
      Info.Unit := Unit;
      Info.Is_Interface_Like := Is_Interface_Like;
      Info.Lang := Languages.Language;
      Info.Origin := Current_Origin;
      Info.Is_Standard_Library := Current_Is_Stdlib;
      Info.Is_Strict_Ada := Current_Is_Strict_Ada;
      Info.File := Current_File;
      Info.Dir_Index := Current_Dir_Index;
      Info.Needed := Current_Origin = Explicit_File;

      if Item in Module.Tree then
         Info.Is_Module := True;
         declare
            Name : constant Optional_Tree :=
              (if Not_Null (Module.Tree (Item).Subprogram)
               then Module.Tree (Item).Subprogram
               else Module.Tree (Item).Name);
         begin
            Info.Name := To_Name (Name);
            Info.Display_Name := Strings.String_Lookup (Display_Image (Name));
         end;
         Import_Clauses := Module.Tree (Item).Import_Clauses;
      elsif Item in Operation.Tree then
         Info.Name := To_Name (Operation.Tree (Item).Name);
         Info.Display_Name := Strings.String_Lookup
           (Display_Image (Operation.Tree (Item).Name));
         Import_Clauses := Operation.Tree (Item).Import_Clauses;
      end if;

      for I in 1 .. Lists.Length (Import_Clauses) loop
         declare
            Import : constant Name_Type :=
              To_Name (Lists.Nth_Element (Import_Clauses, I));
         begin
            if not Import.Is_Empty
              and then Import.First_Element /= "use@"
              --  A use clause for a package within the unit
            then
               Info.Imports.Append (Import);
            end if;
         end;
      end loop;

      Info.Ids := Pending_Ids;
      Pending_Ids.Clear;

      Units.Append (Info);

      if not Info.Name.Is_Empty then
         declare
            Simple : constant String := Info.Name.Last_Element;
            Position : Simple_Name_Maps.Cursor :=
              By_Simple_Name.Find (Simple);
            Inserted : Boolean;
         begin
            if not Simple_Name_Maps.Has_Element (Position) then
               By_Simple_Name.Insert
                 (Simple, Index_Vectors.Empty_Vector, Position, Inserted);
            end if;
            By_Simple_Name (Position).Append (Units.Last_Index);
         end;
      end if;
   end Add_Unit;

   --------------------------
   -- Compute_Needed_Units --
   --------------------------

   procedure Compute_Needed_Units
     (Unresolved_Imports : out Boolean;
      Search_Might_Help : out Boolean)
   is
      Work_List : Index_Vectors.Vector;

      procedure Need (Index : Positive);
      --  Mark the unit as needed, and add it to the work list

      procedure Need (Index : Positive) is
      begin
         if not Units (Index).Needed then
            Units (Index).Needed := True;
            Work_List.Append (Index);
         end if;
      end Need;

      function Same_Key (A, B : Unit_Info) return Boolean is
        (A.Name = B.Name and then A.Is_Interface_Like = B.Is_Interface_Like);
      --  Units with the same key hide one another

      procedure Need_Units_Covered_By
        (Import : Name_Type; Names_Unit : Boolean);
      --  Need the eligible units covered by the import clause, and note
      --  if there are none.  If Names_Unit is True, as for a "with"
      --  clause of the Ada-like languages, the clause names a library
      --  unit, and is unresolved unless a unit has exactly that name.

      procedure Need_Units_Covered_By
        (Import : Name_Type; Names_Unit : Boolean)
      is
         Found : Boolean := False;
      begin
         if Import.Length = 1 and then Import (1) = Star then
            --  "import *" just makes every unit visible
            return;
         end if;
         for I in 1 .. Units.Last_Index loop
            if Units (I).Eligible
              and then not Units (I).Name.Is_Empty
              and then Included_In_Import (Units (I).Name, Import)
            then
               if not Names_Unit or else Import.Last_Element = Star
                 or else Units (I).Name = Import
               then
                  Found := True;
               end if;
               if Names_Unit or else Import.Last_Element /= Star then
                  Need (I);
               end if;
               --  Otherwise, as for "import *", "import A::*" just makes
               --  the units visible; those that are named are needed (see
               --  Is_Visible).
            end if;
         end loop;
         if not Found then
            Unresolved_Imports := True;
         end if;
      end Need_Units_Covered_By;

      procedure Need_Units_Named (Name : Name_Type);
      --  Need the eligible units with exactly this name

      procedure Need_Units_Named (Name : Name_Type) is
         Simple_Position : constant Simple_Name_Maps.Cursor :=
           By_Simple_Name.Find (Name.Last_Element);
      begin
         if Simple_Name_Maps.Has_Element (Simple_Position) then
            for I of Simple_Name_Maps.Element (Simple_Position) loop
               if Units (I).Eligible and then Units (I).Name = Name then
                  Need (I);
               end if;
            end loop;
         end if;
      end Need_Units_Named;

      function Is_Visible (C : Unit_Info; U : Unit_Info) return Boolean;
      --  Return True if unit C might be named by a simple identifier in
      --  unit U: some ancestor of C (or C itself) is covered by an import
      --  clause of U, or is U or one of U's ancestors.

      function Is_Visible (C : Unit_Info; U : Unit_Info) return Boolean is
         Imports : Name_Lists.Vector := U.Imports;
         Std_Prefix : Name_Type;
         Ancestor : Name_Type;
      begin
         if Imports.Is_Empty then
            --  The default import clause (see Default_Import_Clauses)
            declare
               Default : Name_Type := U.Name;
            begin
               if not Default.Is_Empty then
                  Default.Delete_Last;
               end if;
               Default.Append (Star);
               Imports.Append (Default);
            end;
         end if;

         --  The standard imports (see Symbols.Init_Standard_Imports)
         Std_Prefix.Append (Lower (Languages.Standard_Library_Prefix));

         for Component of C.Name loop
            Ancestor.Append (Component);
            if Is_Prefix (Ancestor, U.Name) then
               --  An enclosing unit, or U itself
               return True;
            end if;
            for Import of Imports loop
               if Included_In_Import (Ancestor, Import) then
                  return True;
               end if;
            end loop;
            if Is_Prefix (Std_Prefix, Ancestor) then
               return True;
            end if;
         end loop;
         return False;
      end Is_Visible;

   begin  --  Compute_Needed_Units

      Unresolved_Imports := False;
      Search_Might_Help := False;

      --  Work out which units are hidden by another with the same name:
      --  an explicit unit hides every searched one, and a searched unit
      --  hides those in later directories.
      for I in 1 .. Units.Last_Index loop
         declare
            U : Unit_Info renames Units (I);
         begin
            U.Needed := U.Origin = Explicit_File or else U.Taken;
            U.Eligible := True;
            if U.Origin = Search_File then
               for J in 1 .. Units.Last_Index loop
                  if J /= I and then Same_Key (Units (J), U)
                    and then (Units (J).Origin = Explicit_File
                               or else Units (J).Dir_Index < U.Dir_Index)
                  then
                     U.Eligible := False;
                     exit;
                  end if;
               end loop;
            end if;
            if U.Needed then
               Work_List.Append (I);
            end if;
         end;
      end loop;

      --  Find the closure
      while not Work_List.Is_Empty loop
         declare
            Index : constant Positive := Work_List.Last_Element;
         begin
            Work_List.Delete_Last;

            declare
               U : constant Unit_Info := Units (Index);
               Ancestor : Name_Type;
            begin
               --  The units named in import clauses
               for Import of U.Imports loop
                  Need_Units_Covered_By
                    (Import, Names_Unit => U.Lang in Languages.Ada_Ish);
               end loop;

               --  The ancestors of the unit, and the other parts of it
               for Component of U.Name loop
                  Ancestor.Append (Component);
                  Need_Units_Named (Ancestor);
               end loop;

               --  For the languages that do not require a context clause,
               --  the visible units named by an identifier
               if U.Lang not in Languages.Ada_Ish
                 and then not U.Is_Standard_Library
               then
                  Search_Might_Help := True;
                  for Id of U.Ids loop
                     declare
                        Position : constant Simple_Name_Maps.Cursor :=
                          By_Simple_Name.Find (Id);
                     begin
                        if Simple_Name_Maps.Has_Element (Position) then
                           for I of Simple_Name_Maps.Element (Position) loop
                              if Units (I).Eligible
                                and then not Units (I).Needed
                                and then Is_Visible (Units (I), U)
                              then
                                 Need (I);
                              end if;
                           end loop;
                        end if;
                     end;
                  end loop;
               end if;
            end;
         end;
      end loop;

      if Unresolved_Imports then
         Search_Might_Help := True;
      end if;
   end Compute_Needed_Units;

   function To_File_Name (Name : Name_Type) return String;
   --  Return the components of Name with "-" between them

   function To_File_Name (Name : Name_Type) return String is
      use Ada.Strings.Unbounded;
      Result : Unbounded_String;
   begin
      for Component of Name loop
         if Length (Result) > 0 then
            Append (Result, '-');
         end if;
         Append (Result, Component);
      end loop;
      return To_String (Result);
   end To_File_Name;

   function Unit_Hint (Name : Name_Type) return String;
   --  Return "; did you mean XXX?" if there is a library unit in the
   --  directories that were searched with a name similar to Name

   function Unit_Hint (Name : Name_Type) return String is
      use Ada.Directories;
      use Ada.Strings.Unbounded;
      Wanted : constant String := To_File_Name (Name);
      Best : Unbounded_String;
      Best_Distance : Natural := Natural'Last;

      procedure Try (Directory_Entry : Directory_Entry_Type);
      --  Consider the unit in the file

      procedure Try (Directory_Entry : Directory_Entry_Type) is
         File : constant String := Ada.Characters.Handling.To_Lower
           (Base_Name (Simple_Name (Directory_Entry)));
      begin
         if Spelling.Is_Close (Wanted, File)
           and then Spelling.Distance (Wanted, File) < Best_Distance
         then
            Best := To_Unbounded_String (File);
            Best_Distance := Spelling.Distance (Wanted, File);
         end if;
      end Try;

      Starts_Word : Boolean := True;
      Result : Unbounded_String;
   begin
      for Dir of Search_Directories loop
         begin
            Search (Dir, "*.ads",
                    Filter => (Ordinary_File => True, others => False),
                    Process => Try'Access);
         exception
            when Name_Error | Use_Error =>
               null;
         end;
      end loop;
      if Best_Distance = Natural'Last then
         return "";
      end if;
      for C of To_String (Best) loop
         Append
           (Result,
            (if C = '-' then '.'
             elsif Starts_Word then Ada.Characters.Handling.To_Upper (C)
             else C));
         Starts_Word := C in '-' | '_';
      end loop;
      if Length (Result) >= 3 and then Tail (Result, 3) = "_Io" then
         Result := Head (Result, Length (Result) - 2) & "IO";
      end if;
      return "; did you mean " & '"' & To_String (Result) & '"' & "?";
   end Unit_Hint;

   -----------------------
   -- File_Names_Needed --
   -----------------------

   function File_Names_Needed return String_Vectors.Vector is
      Result : String_Vectors.Vector;

      procedure Add (Name : Name_Type);
      --  Add the file names for Name and its ancestors

      procedure Add (Name : Name_Type) is
         Ancestor : Name_Type;
      begin
         for Component of Name loop
            exit when Component = Star;
            Ancestor.Append (Component);
            declare
               File_Name : constant String := To_File_Name (Ancestor);
            begin
               if not Result.Contains (File_Name) then
                  Result.Append (File_Name);
               end if;
            end;
         end loop;
      end Add;
   begin
      for U of Units loop
         if U.Needed and then U.Is_Strict_Ada then
            Add (U.Name);
            for Import of U.Imports loop
               Add (Import);
            end loop;
         end if;
      end loop;
      return Result;
   end File_Names_Needed;

   ----------------
   -- Is_Defined --
   ----------------

   function Is_Defined (File_Name : String) return Boolean is
     (for some U of Units => U.Is_Strict_Ada
        and then To_File_Name (U.Name) = File_Name);

   ----------------------------
   -- Report_Ambiguous_Units --
   ----------------------------

   procedure Report_Ambiguous_Units (Num_Errors : out Natural) is
      Errors_Reported : Index_Vectors.Vector;
      --  Units already reported as defined twice

      function Same_Key (A, B : Unit_Info) return Boolean is
        (A.Name = B.Name and then A.Is_Interface_Like = B.Is_Interface_Like);
   begin
      Num_Errors := 0;

      --  A needed module defined in two files of the same directory
      --  is ambiguous
      for I in 1 .. Units.Last_Index loop
         declare
            U : Unit_Info renames Units (I);
            use type Strings.U_String;
         begin
            if U.Needed and then U.Origin = Search_File and then U.Is_Module
              and then U.Eligible
              and then not Errors_Reported.Contains (I)
            then
               for J in I + 1 .. Units.Last_Index loop
                  if Units (J).Eligible and then Same_Key (Units (J), U)
                    and then Units (J).Is_Module
                    and then Units (J).File /= U.File
                  then
                     Sem_Error
                       (Units (J).Unit,
                        (if U.Is_Interface_Like then "Interface "
                         else "Body ") & "of " &
                        Strings.To_String (U.Display_Name) &
                        " is also in " & Strings.To_String (U.File) &
                        "; rename or remove one of the files");
                     Num_Errors := Num_Errors + 1;
                     Errors_Reported.Append (J);
                  end if;
               end loop;
            end if;
         end;
      end loop;
   end Report_Ambiguous_Units;

   --------------------
   -- File_Is_Needed --
   --------------------

   function File_Is_Needed (File : String) return Boolean is
      File_Str : constant Strings.U_String := Strings.String_Lookup (File);
      use type Strings.U_String;
   begin
      for U of Units loop
         if U.Needed and then U.File = File_Str then
            return True;
         end if;
      end loop;
      return False;
   end File_Is_Needed;

   ------------------
   -- Name_Is_Used --
   ------------------

   function Name_Is_Used (Name : String) return Boolean is
      Id : constant String := Lower (Name);
   begin
      for U of Units loop
         if U.Needed and then not U.Is_Standard_Library
           and then U.Ids.Contains (Id)
         then
            return True;
         end if;
      end loop;
      return False;
   end Name_Is_Used;

   -----------------------
   -- Take_Needed_Units --
   -----------------------

   procedure Take_Needed_Units (Interfaces, Bodies : in out Lists.List) is

      procedure Inherit_Imports (Index : Positive);
      --  Add to the import clauses of the unit those of its declaration
      --  (if it is a body) and those of the declarations of its ancestors

      procedure Take (Index : Positive);
      --  Take the unit, after any of its ancestors not yet taken.  In
      --  strict Ada a declaration is also taken after those of the units
      --  that it names in with clauses, and a body after the bodies of the
      --  units that it and its declaration need.  This is the order that
      --  instances of generic units require (and elaboration as well).

      procedure Take_Bodies_Needed_By (Index : Positive);
      --  Take the bodies of the units that the unit names in with clauses,
      --  and of those that they need in turn

      procedure Inherit_Imports (Index : Positive) is
         U : Unit_Info renames Units (Index);
         Item : Tree'Class renames Tree_Ptr_Of (U.Unit).all;
         Imports : Lists.List;
         Added : Name_Lists.Vector := U.Imports;
      begin
         if Item in Module.Tree then
            Imports := Module.Tree (Item).Import_Clauses;
         else
            Imports := Operation.Tree (Item).Import_Clauses;
         end if;

         for I in 1 .. Units.Last_Index loop
            if I /= Index and then Units (I).Needed
              and then Units (I).Is_Interface_Like
              and then not Units (I).Name.Is_Empty
              and then Is_Prefix (Units (I).Name, U.Name)
            then
               declare
                  From : Tree'Class renames Tree_Ptr_Of (Units (I).Unit).all;
                  Clauses : constant Lists.List :=
                    (if From in Module.Tree
                     then Module.Tree (From).Import_Clauses
                     else Operation.Tree (From).Import_Clauses);
               begin
                  for J in 1 .. Lists.Length (Clauses) loop
                     declare
                        Clause : constant Optional_Tree :=
                          Lists.Nth_Element (Clauses, J);
                        Name : constant Name_Type := To_Name (Clause);
                     begin
                        if not Name.Is_Empty
                          and then not Added.Contains (Name)
                        then
                           Added.Append (Name);
                           Lists.Append (Imports, Clause);
                        end if;
                     end;
                  end loop;
               end;
            end if;
         end loop;

         if Item in Module.Tree then
            Module.Tree (Item).Import_Clauses := Imports;
         else
            Operation.Tree (Item).Import_Clauses := Imports;
         end if;
      end Inherit_Imports;

      procedure Take_Bodies_Needed_By (Index : Positive) is
      begin
         for Import of Name_Lists.Vector'(Units (Index).Imports) loop
            for I in 1 .. Units.Last_Index loop
               if Units (I).Needed and then Units (I).Is_Strict_Ada
                 and then Units (I).Is_Interface_Like
                 and then not Units (I).Visited
                 and then not Units (I).Name.Is_Empty
                 and then Included_In_Import (Units (I).Name, Import)
               then
                  Units (I).Visited := True;
                  Take_Bodies_Needed_By (I);
                  for J in 1 .. Units.Last_Index loop
                     if Units (J).Needed and then not Units (J).Taken
                       and then not Units (J).Is_Interface_Like
                       and then Units (J).Name = Units (I).Name
                     then
                        Take (J);
                     end if;
                  end loop;
               end if;
            end loop;
         end loop;
      end Take_Bodies_Needed_By;

      procedure Take (Index : Positive) is
         U : Unit_Info renames Units (Index);
      begin
         U.Taken := True;

         if U.Is_Strict_Ada and then U.Is_Interface_Like then
            for Import of Name_Lists.Vector'(U.Imports) loop
               for I in 1 .. Units.Last_Index loop
                  if Units (I).Needed and then not Units (I).Taken
                    and then Units (I).Is_Strict_Ada
                    and then Units (I).Is_Interface_Like
                    and then not Units (I).Name.Is_Empty
                    and then Included_In_Import (Units (I).Name, Import)
                  then
                     Take (I);
                  end if;
               end loop;
            end loop;

         elsif U.Is_Strict_Ada then
            for I in 1 .. Units.Last_Index loop
               if Units (I).Needed and then Units (I).Is_Interface_Like
                 and then not Units (I).Visited
                 and then Units (I).Name = U.Name
               then
                  Units (I).Visited := True;
                  Take_Bodies_Needed_By (I);
               end if;
            end loop;
            Take_Bodies_Needed_By (Index);
         end if;

         if U.Name.Length > 1 then
            for I in 1 .. Units.Last_Index loop
               if Units (I).Needed and then not Units (I).Taken
                 and then Units (I).Is_Interface_Like = U.Is_Interface_Like
                 and then not Units (I).Name.Is_Empty
                 and then Units (I).Name.Length < U.Name.Length
                 and then Is_Prefix (Units (I).Name, U.Name)
               then
                  Take (I);
               end if;
            end loop;
         end if;

         if U.Is_Interface_Like then
            Lists.Append (Interfaces, U.Unit);
         else
            Lists.Append (Bodies, U.Unit);
         end if;
      end Take;

      function Import_Clauses_Of (U : Unit_Info) return Lists.List is
        (if Tree_Ptr_Of (U.Unit).all in Module.Tree
         then Module.Tree (Tree_Ptr_Of (U.Unit).all).Import_Clauses
         else Operation.Tree (Tree_Ptr_Of (U.Unit).all).Import_Clauses);

      function Is_Users (U : Unit_Info) return Boolean is
      --  Return True for a unit of strict Ada that isn't in the run-time
      --  library
        (U.Needed and then not U.Taken and then U.Is_Strict_Ada
         and then not U.Name.Is_Empty
         and then U.Name.First_Element not in
           "ada" | "interfaces" | "system" | "a2x");

      procedure Check_With_Clauses (U : Unit_Info) is
      --  Report the with clauses that name a unit that was not found
         Clauses : constant Lists.List := Import_Clauses_Of (U);
      begin
         for I in 1 .. Lists.Length (Clauses) loop
            declare
               Clause : constant Optional_Tree :=
                 Lists.Nth_Element (Clauses, I);
               Name : constant Name_Type := To_Name (Clause);
            begin
               if not Name.Is_Empty and then Name.Last_Element /= Star
                 and then Name.First_Element not in "use@" | "a2x"
                 and then (for all Other of Units => Other.Name /= Name)
               then
                  Legality_Error
                    ("Library unit " & Display_Image (Clause) & " not found"
                       & Unit_Hint (Name),
                     Find_Source_Pos (Clause));
                  Is_Unit_Missing := True;
               end if;
            end;
         end loop;
      end Check_With_Clauses;

      procedure Check_Use_Clauses (U : Unit_Info) is
      --  Report the use clauses in the context clause for a package that is
      --  not named in a with clause
         Clauses : constant Lists.List := Import_Clauses_Of (U);

         function Is_Withed (Name : String) return Boolean is
           (Name = U.Name.First_Element
            or else Name in "a2x" | "standard" | "ascii"
            or else
              (for some I in 1 .. Lists.Length (Clauses) =>
                 not To_Name (Lists.Nth_Element (Clauses, I)).Is_Empty
                 and then To_Name (Lists.Nth_Element (Clauses, I))
                   .Last_Element /= Star
                 and then To_Name (Lists.Nth_Element (Clauses, I))
                   .First_Element = Name));

         function With_Hint (Name : String) return String;
         --  Suggest one of the units named in a with clause, if possible

         function With_Hint (Name : String) return String is
         begin
            for I in 1 .. Lists.Length (Clauses) loop
               declare
                  Other : constant Name_Type :=
                    To_Name (Lists.Nth_Element (Clauses, I));
               begin
                  if not Other.Is_Empty and then Other.Last_Element /= Star
                    and then Spelling.Is_Close (Name, Other.First_Element)
                  then
                     return "; did you mean " & '"' & Other.First_Element
                       & '"' & "?";
                  end if;
               end;
            end loop;
            return "";
         end With_Hint;

         function Is_Made_Visible (Name : String) return Boolean is
         --  Return True if another use clause might make Name visible
         begin
            for I in 1 .. Lists.Length (Clauses) loop
               declare
                  Used : Name_Type := To_Name (Lists.Nth_Element (Clauses, I));
               begin
                  if Used.Length > 1 and then Used.Last_Element = Star
                    and then Used.First_Element /= "use@"
                    and then Is_Withed (Used.First_Element)
                  then
                     if Used.First_Element not in
                       "ada" | "interfaces" | "system"
                         | "a2x" | "standard" | "ascii"
                     then
                        --  TBD: Look for Name in the package
                        return True;
                     end if;
                     Used.Replace_Element (Used.Last_Index, Name);
                     if (for some Other of Units => Other.Name = Used) then
                        return True;
                     end if;
                  end if;
               end;
            end loop;
            return False;
         end Is_Made_Visible;
      begin
         for I in 1 .. Lists.Length (Clauses) loop
            declare
               Clause : constant Optional_Tree :=
                 Lists.Nth_Element (Clauses, I);
               Name : Name_Type := To_Name (Clause);
            begin
               if Name.Length > 1 and then Name.Last_Element = Star
                 and then Name.First_Element /= "use@"
                 and then not Is_Withed (Name.First_Element)
                 and then not Is_Made_Visible (Name.First_Element)
               then
                  Legality_Error
                    ("There is no with clause for " & Name.First_Element
                       & With_Hint (Name.First_Element),
                     Find_Source_Pos (Clause));
                  Is_Unit_Missing := True;
               elsif Name.Length > 2 and then Name.Last_Element = Star
                 and then Name.First_Element in "ada" | "interfaces"
               then
                  Name.Delete_Last;
                  if (for all Other of Units => Other.Name /= Name) then
                     Legality_Error
                       ("There is no with clause for "
                        & Display_Image (Prefix (Clause)) & Unit_Hint (Name),
                        Find_Source_Pos (Clause));
                     Is_Unit_Missing := True;
                  end if;
               end if;
            end;
         end loop;
      end Check_Use_Clauses;

      procedure Add_Declaration (Index : Positive) is
      --  The unit is a subprogram body that is also the declaration of the
      --  subprogram, RM 10.1.4 (4).  Add a declaration for the other units,
      --  since bodies are analyzed after all declarations.
         Info : Unit_Info := Units (Index);
         Its_Body : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Info.Unit).all);
         Decl : Operation.Tree := Its_Body;
      begin
         Decl.Statements := Null_Optional_Tree;
         Decl.Is_Def := False;
         Info.Unit := Copy_Tree (Optional (Decl));
         Operation.Tree (Tree_Ptr_Of (Info.Unit).all).Import_Clauses :=
           Its_Body.Import_Clauses;
         Operation.Tree (Tree_Ptr_Of (Info.Unit).all).Aspects :=
           Its_Body.Aspects;
         Info.Is_Interface_Like := True;
         Its_Body.Preconditions := Null_Optional_Tree;
         Its_Body.Postconditions := Null_Optional_Tree;
         Units.Append (Info);
      end Add_Declaration;

   begin  --  Take_Needed_Units
      Identifier.Make_Hook := null;
      Pending_Ids.Clear;

      for I in 1 .. Units.Last_Index loop
         if Units (I).Needed and then not Units (I).Taken
           and then Units (I).Is_Strict_Ada
           and then not Units (I).Is_Interface_Like
           and then not Units (I).Is_Module
           and then not Units (I).Name.Is_Empty
           and then not Lists.Is_Empty (Operation.Tree
             (Tree_Ptr_Of (Units (I).Unit).all).Operation_Inputs)
           and then
             (for all Other of Units =>
                not Other.Needed or else not Other.Is_Interface_Like
                or else Other.Name /= Units (I).Name)
           and then
             (for some Other of Units =>
                Other.Needed and then Other.Name /= Units (I).Name
                and then
                  (for some Import of Other.Imports =>
                     Import = Units (I).Name))
         then
            Add_Declaration (I);
         end if;
      end loop;

      for U of Units loop
         if Is_Users (U) then
            Check_With_Clauses (U);
         end if;
      end loop;

      for I in 1 .. Units.Last_Index loop
         if Units (I).Needed and then not Units (I).Taken
           and then Units (I).Is_Strict_Ada
         then
            Inherit_Imports (I);
            if Is_Users (Units (I)) then
               Check_Use_Clauses (Units (I));
            end if;
         end if;
      end loop;

      for I in 1 .. Units.Last_Index loop
         if Units (I).Needed and then not Units (I).Taken then
            Take (I);
         end if;
      end loop;
   end Take_Needed_Units;

   --------------------
   -- Main_Procedure --
   --------------------

   function Main_Procedure (File : String) return String is
      File_Str : constant Strings.U_String := Strings.String_Lookup (File);
      use type Strings.U_String;
      use type Operation.Operation_Kind_Enum;
   begin
      for U of reverse Units loop
         if U.File = File_Str and then not U.Is_Module
           and then not U.Is_Interface_Like
         then
            declare
               Op : Operation.Tree renames
                 Operation.Tree (Tree_Ptr_Of (U.Unit).all);
            begin
               if Op.Operation_Kind = Operation.Procedure_Operation
                 and then Lists.Is_Empty (Op.Operation_Inputs)
               then
                  return Strings.To_String (U.Display_Name);
               end if;
            end;
         end if;
      end loop;
      return "";
   end Main_Procedure;

end PSC.Trees.Semantics.Library_Units;
