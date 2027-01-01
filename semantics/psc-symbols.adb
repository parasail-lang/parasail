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

with Ada.Strings.Fixed;
with System.Storage_Elements;
with Ada.Characters.Handling;
with Ada.Text_IO;
with Ada.Unchecked_Deallocation;
with PSC.Languages;
with PSC.Spelling;
with PSC.Strings; pragma Elaborate (PSC.Strings);
with PSC.Trees;  use PSC.Trees;
with PSC.Trees.Lists;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Module;
with PSC.Trees.Operation;
with PSC.Trees.Semantics;
with PSC.Trees.Semantics.Info;
with PSC.Trees.Semantics.Strict_Ada;
with PSC.Trees.Qualified_Name;
with Ada.Containers.Hashed_Maps;
package body PSC.Symbols is
   use type Ada.Containers.Hash_Type;

   subtype Sym_Table_Entry_Ref is Symbol_Tables.Element_Ref;
   use type Sym_Table_Entry_Ref;

   Debug_Import_Clauses : constant Boolean := False;

   --  These are used for the default and standard import clauses
   Star_Str : constant Strings.U_String := Strings.String_Lookup ("*");
   Standard_Str : constant Strings.U_String :=
     Strings.String_Lookup ("Standard");
   Standard_Import_Clauses : Lists.List := Lists.Empty_List;

   Local_Use_Str : constant Strings.U_String :=
     Strings.String_Lookup ("use@");
   --  First part of an import clause that stands for a use clause for a
   --  package declared within a unit in strict Ada
   Package_Standard_Clauses : Lists.List := Lists.Empty_List;
   --  The second is just "Standard.*", for the Ada-like languages.
   --  Both are initialized on first use.

   Region_Table : Region_Vectors.Vector;

   ------- Local Subprograms ----------

   procedure Init_Standard_Imports is
   --  Initialize the Standard_Import_Clauses to
   --  PSL::Core::* and PSL::Containers::*
   begin
      if not Lists.Is_Empty (Standard_Import_Clauses) then
         --  Already done
         return;
      end if;

      declare
         Std_Lib_Str : constant Strings.U_String := Strings.String_Lookup
           (Languages.Standard_Library_Prefix);
         Core_Str : constant Strings.U_String := Strings.String_Lookup
           (Languages.Standard_Library_Core_Module);
         Containers_Str : constant Strings.U_String :=
           Strings.String_Lookup
             (Languages.Standard_Library_Containers_Module);
      begin
         if Languages.Language in Languages.Ada_Ish then
            --  Include Standard.*
            Lists.Append (Package_Standard_Clauses,
              Qualified_Name.Make
                (Prefix => Identifier.Make
                   (Standard_Str),
                 Id => Identifier.Make (Star_Str)));
         end if;
         Lists.Append (Standard_Import_Clauses,
           Qualified_Name.Make
             (Prefix => Qualified_Name.Make
                (Prefix => Identifier.Make (Std_Lib_Str),
                 Id => Identifier.Make (Core_Str)),
              Id => Identifier.Make (Star_Str)));
         Lists.Append (Standard_Import_Clauses,
           Qualified_Name.Make
             (Prefix => Qualified_Name.Make
                (Prefix => Identifier.Make (Std_Lib_Str),
                 Id => Identifier.Make (Containers_Str)),
              Id => Identifier.Make (Star_Str)));
      end;
   end Init_Standard_Imports;

   function Sym_Strings (Sym : Sym_Ptr) return Str_Array is
   --  Return array of strings corresponding to full name of symbol
      use type Strings.U_String;

      function Count_Strings return Positive is
         --  Return count of strings in full name of Sym
         Next_Region : Region_Ptr := Sym.Enclosing_Region;
         Num_Strings : Positive := 1;
      begin
         --  Count number of non-null symbols in enclosing scopes
         while Next_Region /= null loop
            if Next_Region.Associated_Symbol /= null
              and then
                Next_Region.Associated_Symbol.Str /= Strings.Null_U_String
            then
               Num_Strings := Num_Strings + 1;
            end if;
            Next_Region := Next_Region.Enclosing_Region;
         end loop;
         return Num_Strings;
      end Count_Strings;

      Result : Str_Array (1 .. Count_Strings);

      Next_Region : Region_Ptr := Sym.Enclosing_Region;
      Index : Positive := Result'Last;
   begin
      --  Put strings into array
      Result (Index) := Sym.Str;
      while Next_Region /= null loop
         if Next_Region.Associated_Symbol /= null
           and then
             Next_Region.Associated_Symbol.Str /= Strings.Null_U_String
         then
            Index := Index - 1;
            Result (Index) := Next_Region.Associated_Symbol.Str;
         end if;
         Next_Region := Next_Region.Enclosing_Region;
      end loop;

      pragma Assert (Index = 1);  --  Array fully initialized

      return Result;
   end Sym_Strings;

   function Name_Strings (Import_Clause : Optional_Tree) return Str_Array is
   --  Return array of strings corresponding to import clause
      use type Strings.U_String;

      function Count_Strings return Positive is
         --  Return count of strings in name in Import_Clause

         Num_Strings : Natural := 0;
         Name : Optional_Tree := Import_Clause;
      begin
         --  Count number of names in qualified/selected/property name
         --  (or 1 if simple ident)
         while Not_Null (Name) loop
            Num_Strings := Num_Strings + 1;
            Name := Semantics.Prefix (Name);
         end loop;
         return Num_Strings;
      end Count_Strings;

      Result : Str_Array (1 .. Count_Strings);

      Index : Positive := Result'Last + 1;
      Name : Optional_Tree := Import_Clause;
   begin
      --  Put identifier strings into array, in reverse order
      while Not_Null (Name) loop
         Index := Index - 1;
         Result (Index) := Identifier.Tree
           (Tree_Ptr_Of (Semantics.Suffix (Name)).all).Str;

         Name := Semantics.Prefix (Name);
      end loop;

      pragma Assert (Index = 1);  --  Array fully initialized

      return Result;
   end Name_Strings;

   function Symbol_Included_In_Import
     (Sym : Sym_Ptr; Import_Clause : Optional_Tree) return Boolean
   is
   --  Return True if Sym is covered by Import_Clause
      Import_Tree : Trees.Tree'Class renames Tree_Ptr_Of (Import_Clause).all;
      Import_Strs : constant Str_Array := Name_Strings (Import_Clause);
      pragma Assert (Import_Strs'First = 1);
      Sym_Strs : constant Str_Array := Sym_Strings (Sym);
      pragma Assert (Sym_Strs'First = 1);
      use type Strings.U_String;
   begin
      for I in 1 .. Sym_Strs'Length loop
         if I > Import_Strs'Length then
            --  Import_Strs ran out too soon
            return False;
         elsif Import_Strs (I) = Star_Str then
            --  Import_Strs ends with a "*" so we are all set
            pragma Assert (I = Import_Strs'Length);  --  "*" should be last
            return True;
         elsif Import_Strs (I) /= Sym_Strs (I) then
            --  Mismatch
            return False;
         end if;
      end loop;

      --  All strings match
      return True;
   end Symbol_Included_In_Import;

   function Symbol_Included_In_Import_Clauses
     (Sym : Sym_Ptr; Import_Clauses : Lists.List) return Boolean
   is
   --  Return True if Sym is covered by one of the Import_Clauses
      use Ada.Text_IO;
   begin
      for I in 1 ..  Trees.Lists.Length (Import_Clauses) loop
         if Symbol_Included_In_Import (Sym,
           Trees.Lists.Nth_Element (Import_Clauses, I))
         then
            if Debug_Import_Clauses then
               Put_Line (Sym_Name (Sym) &
                 " is included in import of " &
                 Trees.Subtree_Image
                   (Trees.Lists.Nth_Element
                      (Import_Clauses, I)));
            end if;
            return True;
         end if;
      end loop;
      return False;
   end Symbol_Included_In_Import_Clauses;

   function Symbol_Included_In_Standard_Imports (Sym : Sym_Ptr)
     return Boolean is
   --  Return True if Sym is covered by standard imports
   begin
      --  Do one-time initialization of "standard" imports
      Init_Standard_Imports;

      return Symbol_Included_In_Import_Clauses (Sym, Standard_Import_Clauses)
        or else Symbol_Included_In_Import_Clauses
          (Sym, Package_Standard_Clauses);
   end Symbol_Included_In_Standard_Imports;

   function Next_For_Lookup (Region : Region_Ptr) return Region_Ptr is
     (if Region.Lookup_Parent /= null then Region.Lookup_Parent
      else Region.Enclosing_Region);
   --  Return the region in which to look for a name not found in Region

   function Region_Is_In_Lookup_Chain
     (Encloser : Region_Ptr; Enclosed : Region_Ptr) return Boolean is
   --  Return True if names in Encloser are directly visible in Enclosed
      Next : Region_Ptr := Enclosed;
   begin
      while Next /= null loop
         if Next = Encloser
           or else (Next.Syms /= null and then Encloser /= null
                    and then Next.Syms = Encloser.Syms)
         then
            return True;
         end if;
         Next := Next_For_Lookup (Next);
      end loop;
      return False;
   end Region_Is_In_Lookup_Chain;

   package Direct_Symbols is new PSC.Vectors (Sym_Ptr);
   use type Direct_Symbols.Elem_Index;
   Direct_Table : Direct_Symbols.Vector;

   function Hash_Sym (Sym : Sym_Ptr) return Ada.Containers.Hash_Type is
     (Ada.Containers.Hash_Type (Sym.Index)
      + 31 * Ada.Containers.Hash_Type
        (Strings.Index (Sym.Str)));

   package Direct_Maps is new Ada.Containers.Hashed_Maps
     (Key_Type => Sym_Ptr, Element_Type => Natural,
      Hash => Hash_Sym, Equivalent_Keys => "=");
   Direct_Map : Direct_Maps.Map;
   --  The index of a symbol in Direct_Table

   function Direct_Name (Sym : Sym_Ptr) return Strings.U_String is
      Position : Direct_Maps.Cursor := Direct_Map.Find (Sym);
      Index : Direct_Symbols.Elem_Index;
      Inserted : Boolean;
   begin
      if not Direct_Maps.Has_Element (Position) then
         Direct_Symbols.Add_Element (Direct_Table, Sym, Index);
         Direct_Map.Insert (Sym, Natural (Index), Position, Inserted);
      end if;
      declare
         Image : constant String :=
           Natural'Image (Direct_Maps.Element (Position));
      begin
         return Strings.String_Lookup
           ("!!" & Image (Image'First + 1 .. Image'Last));
      end;
   end Direct_Name;

   function Innermost_Import_Clauses (Starting_Region : Region_Ptr)
     return Trees.Lists.List is
   --  Return Import_Clauses from innermost standalone module
   --  or operation including Starting_Region.  Return empty list
   --  if none.
      Next_Region : Region_Ptr := Starting_Region;
      use Trees;
   begin
      while Next_Region /= null loop
         if Next_Region.Associated_Symbol /= null and then
           not Lists.Is_Empty (Next_Region.Associated_Symbol.Import_Clauses)
         then
            --  Found a non-null list of import clauses
            return Next_Region.Associated_Symbol.Import_Clauses;
         end if;
         Next_Region := Next_For_Lookup (Next_Region);
      end loop;
      --  No standalone enclosing module found (not expected!)
      pragma Assert (Starting_Region = null or else
        Starting_Region.Enclosing_Region = null);
      return Lists.Empty_List;
   end Innermost_Import_Clauses;

   function Is_Formal_Subprogram (Sym : Sym_Ptr) return Boolean is
   --  Return True if Sym is the declaration, in an instance, of a formal
   --  subprogram of the generic unit
     (Sym.Kind = Operation_Sym_Kind
        and then Not_Null (Sym.Definition)
        and then Tree_Ptr_Of (Sym.Definition).all in Operation.Tree
        and then Operation.Tree (Tree_Ptr_Of (Sym.Definition).all).Is_Formal);

   function Set_Use_Position (Pos : Source_Positions.Source_Position)
     return Source_Positions.Source_Position
   is
      Result : constant Source_Positions.Source_Position := Use_Position;
   begin
      Use_Position := Pos;
      Use_Clause_Position := Pos;
      return Result;
   end Set_Use_Position;

   function Is_Declared_Later (Sym : Sym_Ptr) return Boolean is
   --  Return True if Sym is declared after Use_Position
      use type Source_Positions.Line_Number;
      use type Source_Positions.Column_Number;
      use type Strings.U_String_Index;
   begin
      return Use_Position.Line > 0
        and then Sym.Kind in Object_Sym_Kind | Operation_Sym_Kind
        and then Sym.Completion_Of = null
        and then Sym.Source_Pos.File = Use_Position.File
        and then
          (Sym.Source_Pos.Line > Use_Position.Line
           or else (Sym.Source_Pos.Line = Use_Position.Line
                    and then Sym.Source_Pos.Col > Use_Position.Col))
        and then Is_Strict_Ada_Region (Sym.Enclosing_Region)
        and then (for all C of Strings.To_String (Sym.Str) => C /= '@');
   end Is_Declared_Later;

   function Apply_Import_Filter
     (Sym : Sym_Ptr;
      Orig_Region : Region_Ptr)
      return Sym_Ptr is
   --  Return Sym if Orig_Region is null or it is not a standalone item
   --  or if import clauses make it visible.
   --  Otherwise return null.  Also return null if Sym is a formal subprogram
   --  of an instance that Orig_Region is not in.
   begin
      if Orig_Region /= null and then Is_Formal_Subprogram (Sym)
        and then not Region_Encloses_Region
          (Encloser => Sym.Enclosing_Region, Enclosed => Orig_Region)
        and then not Region_Is_In_Lookup_Chain
          (Encloser => Sym.Enclosing_Region, Enclosed => Orig_Region)
      then
         return null;
      elsif Orig_Region /= null and then Is_Declared_Later (Sym) then
         return null;
      elsif Orig_Region /= null and then Sym.Kind = Operation_Sym_Kind
        and then Sym.Completion_Of /= null
        and then not Trees.Lists.Is_Empty (Sym.Import_Clauses)
      then
         --  This is the body of a library subprogram that has a separate
         --  declaration, which is the one to use.
         return Apply_Import_Filter (Sym.Completion_Of, Orig_Region);
      elsif Orig_Region = null
        or else Trees.Lists.Is_Empty (Sym.Import_Clauses)
      then
         --  No Orig_Region specified, or Sym not a standalone item.
         return Sym;
      else
         --  This corresponds to a standalone operation/module.
         --  Only return it if it is "visible" via an import
         --  or encloses the Orig_Region, or Orig_Region is
         --  Library_Region
         if Orig_Region = Library_Region
           or else Region_Encloses_Region
             (Encloser => Sym.Nested_Region,
              Enclosed => Orig_Region)
         then
            --  Visible because is enclosing or we are
            --  at library level.
            return Sym;
         end if;

         declare
            Import_Clauses : constant Trees.Lists.List :=
              Innermost_Import_Clauses (Orig_Region);
            use Ada.Text_IO;
         begin
            if Symbol_Included_In_Import_Clauses
              (Sym, Import_Clauses)
            then
               return Sym;
            end if;

            if Symbol_Included_In_Standard_Imports (Sym) then
               return Sym;
            end if;

            if Ada.Strings.Fixed.Tail (Strings.To_String (Sym.Str), 7) =
              "@Shared"
            then
               --  Instances of a generic unit of strict Ada use this
               return Sym;
            end if;

            if Debug_Import_Clauses then
               Put_Line (Sym_Name (Sym) & " NOT included in:");
               for I in 1 ..
                 Trees.Lists.Length (Import_Clauses) loop
                  Put_Line ("  import " & Trees.Subtree_Image
                    (Trees.Lists.Nth_Element (Import_Clauses, I)));
               end loop;
               Put_Line (" nor in standard imports:");
               for I in 1 ..
                 Trees.Lists.Length (Standard_Import_Clauses) loop
                  Put_Line ("  import " & Trees.Subtree_Image
                    (Trees.Lists.Nth_Element
                      (Standard_Import_Clauses, I)));
               end loop;
            end if;
            --  Not visible
            return null;
         end;
      end if;
   end Apply_Import_Filter;

   function Used_Local_Package
     (Names : Str_Array; Orig_Region : Region_Ptr) return Sym_Ptr is
   --  Names is "use@" and the name of a package that is declared within
   --  a unit in strict Ada, followed by "*".  Return the symbol of the
   --  package, or null if it is not directly visible from Orig_Region.
      Next : Region_Ptr := Orig_Region;
      Result : Sym_Ptr := null;

      function Find_Module (Region : Region_Ptr; Name : Strings.U_String)
        return Sym_Ptr is
         Sym : Sym_Ptr := Lookup_In_Region (Region, Name);
      begin
         while Sym /= null
           and then (Sym.Kind /= Module_Sym_Kind
                     or else Sym.Nested_Region = null)
         loop
            Sym := Next_Homonym_In_Region (Sym);
         end loop;
         return Sym;
      end Find_Module;
   begin
      while Next /= null and then Result = null loop
         Result := Find_Module (Next, Names (Names'First + 1));
         Next := Next_For_Lookup (Next);
      end loop;
      for I in Names'First + 2 .. Names'Last - 1 loop
         exit when Result = null;
         Result := Find_Module (Result.Nested_Region, Names (I));
      end loop;
      return Result;
   end Used_Local_Package;

   function Lookup_In_Import_Clauses
     (Str : Strings.U_String; Import_Clauses : Lists.List;
      Orig_Region : Region_Ptr) return Sym_Ptr
   is
   --  See if the given Str denotes a name made directly visible
   --  by an import clause.
   --  Complain if there is more than one (use Orig_Region for Source-Pos).
   --  Return non-null Sym_Ptr if found.
      Result : Sym_Ptr := null;
   begin
      for I in 1 .. Lists.Length (Import_Clauses) loop
         declare
            Import_Clause : constant Optional_Tree :=
              Lists.Nth_Element (Import_Clauses, I);
            Import_Strs : constant Str_Array := Name_Strings (Import_Clause);
            use type Strings.U_String;
         begin
            if Import_Strs'Length > 1
              and then
                (Import_Strs (Import_Strs'Last) = Str
                 or else Import_Strs (Import_Strs'Last) = Star_Str)
            then
               --  Only interested in cases like X::<str> or X::*
               declare
                  Prefix : constant Optional_Tree :=
                    Semantics.Prefix (Import_Clause);
                  Is_Local : constant Boolean :=
                    Import_Strs (Import_Strs'First) = Local_Use_Str;
                  Prefix_Sym : Sym_Ptr :=
                    (if Is_Local
                     then Used_Local_Package (Import_Strs, Orig_Region)
                     else Lookup_Standalone_Item (Library_Region, Prefix));
               begin
                  if Prefix_Sym = null and then Import_Strs'Length = 2
                    and then Languages.Language in Languages.Ada_Ish
                  then
                     --  Might be a package within Standard, namely ASCII
                     Prefix_Sym := Lookup_Standalone_Item
                       (Library_Region, Identifier.Make (Standard_Str));
                     if Prefix_Sym /= null then
                        Prefix_Sym := Lookup_In_Region
                          (Prefix_Sym.Nested_Region,
                           Import_Strs (Import_Strs'First));
                     end if;
                  end if;

                  if Prefix_Sym /= null
                    and then not Region_Encloses_Region
                      (Encloser => Prefix_Sym.Nested_Region,
                       Enclosed => Orig_Region)
                  then
                     --  Lookup in region, unless is an enclosing region
                     declare
                        New_Result : constant Sym_Ptr :=
                          Lookup_In_Region (Prefix_Sym.Nested_Region, Str);
                        use Ada.Text_IO;
                     begin
                        if Debug_Import_Clauses then
                           Put_Line ("Looking up " & Strings.To_String (Str) &
                             " against import " &
                             Subtree_Image (Import_Clause) & "; found = " &
                             Boolean'Image (New_Result /= null));
                        end if;
                        if New_Result /= null then
                           if Result = null then
                              --  First match
                              Result := New_Result;
                           elsif New_Result /= Result and then not Is_Local
                           then
                              --  Ambiguous result.  (The same symbol can
                              --  be found twice, if two clauses are the
                              --  same.)
                              Semantics.Sem_Error (
                                "Ambiguous definitions for " &
                                  Strings.To_String (Str) & " at " &
                                  Source_Positions.Image (Result.Source_Pos) &
                                  " and " &
                                  Source_Positions.Image
                                    (New_Result.Source_Pos),
                                Src_Pos =>
                                  Orig_Region.Associated_Symbol.Source_Pos);
                           end if;
                        end if;
                     end;
                  end if;
               end;
            end if;
         end;
      end loop;

      return Result;
   end Lookup_In_Import_Clauses;

   function Used_Package
     (Clause : Optional_Tree; Orig_Region : Region_Ptr;
      Clauses : Lists.List := Lists.Empty_List) return Region_Ptr;
   --  Return the region of the package named in Clause, if it is a use
   --  clause ("X.Y.*") in strict Ada, or null.  Also return null if the
   --  package encloses Orig_Region.  X can be a child of a package that is
   --  named in one of the Clauses.

   function Used_Package_Sym
     (Clause : Optional_Tree; Orig_Region : Region_Ptr;
      Clauses : Lists.List := Lists.Empty_List) return Sym_Ptr;
   --  The same, but return the symbol, also if it encloses Orig_Region

   function Used_Package_Sym
     (Clause : Optional_Tree; Orig_Region : Region_Ptr;
      Clauses : Lists.List := Lists.Empty_List) return Sym_Ptr is
      Strs : constant Str_Array := Name_Strings (Clause);
      Sym : Sym_Ptr;
      use type Strings.U_String;
   begin
      if Strs'Length < 2 or else Strs (Strs'Last) /= Star_Str then
         return null;
      elsif Strs (Strs'First) = Local_Use_Str then
         Sym := Used_Local_Package (Strs, Orig_Region);
         for I in 1 .. Lists.Length (Clauses) loop
            exit when Sym /= null;
            --  Perhaps it is within a package that another clause names
            declare
               Other : constant Optional_Tree :=
                 Lists.Nth_Element (Clauses, I);
               Other_Strs : constant Str_Array := Name_Strings (Other);
            begin
               if Other_Strs'Length >= 2
                 and then Other_Strs (Other_Strs'Last) = Star_Str
                 and then Other_Strs (Other_Strs'First) /= Standard_Str
               then
                  Sym :=
                    (if Other_Strs (Other_Strs'First) = Local_Use_Str
                     then Used_Local_Package (Other_Strs, Orig_Region)
                     else Lookup_Standalone_Item
                       (Library_Region, Semantics.Prefix (Other)));
                  for J in Strs'First + 1 .. Strs'Last - 1 loop
                     exit when Sym = null;
                     Sym :=
                       (if Sym.Nested_Region = null
                          or else Sym.Nested_Region.Syms = null
                        then null
                        else Lookup_In_Region (Sym.Nested_Region, Strs (J)));
                  end loop;
                  if Sym /= null and then Sym.Kind /= Module_Sym_Kind then
                     Sym := null;
                  end if;
               end if;
            end;
         end loop;
      else
         Sym := Lookup_Standalone_Item
           (Library_Region, Semantics.Prefix (Clause));
         if Sym = null and then Strs'Length = 2 then
            --  Might be a package within Standard, namely ASCII
            Sym := Lookup_Standalone_Item
              (Library_Region, Identifier.Make (Standard_Str));
            if Sym /= null then
               Sym := Lookup_In_Region
                 (Sym.Nested_Region, Strs (Strs'First));
            end if;
         end if;
         for I in 1 .. Lists.Length (Clauses) loop
            exit when Sym /= null;
            declare
               Other : constant Optional_Tree :=
                 Lists.Nth_Element (Clauses, I);
               Other_Strs : constant Str_Array := Name_Strings (Other);
               Name : Optional_Tree;
            begin
               if Other_Strs'Length >= 2
                 and then Other_Strs (Other_Strs'Last) = Star_Str
                 and then Other_Strs (Other_Strs'First) not in
                   Local_Use_Str | Standard_Str
               then
                  Name := Semantics.Prefix (Other);
                  for J in Strs'First .. Strs'Last - 1 loop
                     Name := Qualified_Name.Make
                       (Prefix => Name, Id => Identifier.Make (Strs (J)));
                  end loop;
                  Sym := Lookup_Standalone_Item (Library_Region, Name);
               end if;
            end;
         end loop;
      end if;
      return Sym;
   end Used_Package_Sym;

   function Used_Package
     (Clause : Optional_Tree; Orig_Region : Region_Ptr;
      Clauses : Lists.List := Lists.Empty_List) return Region_Ptr is
      Sym : constant Sym_Ptr := Used_Package_Sym
        (Clause, Orig_Region, Clauses);
   begin
      if Sym = null or else Sym.Nested_Region = null
        or else Sym.Nested_Region.Syms = null
        or else Region_Encloses_Region
          (Encloser => Sym.Nested_Region, Enclosed => Orig_Region)
      then
         return null;
      end if;
      return Sym.Nested_Region;
   end Used_Package;

   function With_Use_Marker (Clause : Optional_Tree) return Optional_Tree is
   --  Return the name with "use@" added in front, which Used_Package looks up
   --  from the place of the clause
      Result : Optional_Tree := Identifier.Make (Local_Use_Str);
   begin
      for Str of Name_Strings (Clause) loop
         Result := Qualified_Name.Make
           (Prefix => Result, Id => Identifier.Make (Str));
      end loop;
      return Result;
   end With_Use_Marker;

   procedure Add_Use_Clause
     (Region : Region_Ptr; Clause : Trees.Optional_Tree;
      Source_Pos : Source_Positions.Source_Position)
   is
      Index : Use_Clause_Vectors.Elem_Index;
   begin
      if Region.Syms = null then
         Region.Syms := new Region_Symbols;
      end if;
      Use_Clause_Vectors.Add_Element
        (Region.Syms.Use_Clauses,
         (Clause => Clause, Source_Pos => Source_Pos, Region => Region,
          Used => null),
         Index);
   end Add_Use_Clause;

   function Clauses_Before
     (Info : Use_Clause_Info; Import_Clauses : Lists.List)
     return Lists.List
   is
   --  Return the Import_Clauses, and the use clauses that apply to Info.  A
   --  clause has no effect on the names in it.
      use type Use_Clause_Vectors.Elem_Index;
      use type Source_Positions.Source_Position;
      Result : Lists.List := Lists.Empty_List;
      R : Region_Ptr := Info.Region;
   begin
      for I in 1 .. Lists.Length (Import_Clauses) loop
         Lists.Append (Result, Lists.Nth_Element (Import_Clauses, I));
      end loop;
      while R /= null loop
         if R.Syms /= null then
            for I in 1 .. Use_Clause_Vectors.Num_Elements
              (R.Syms.Use_Clauses)
            loop
               declare
                  Other : constant Use_Clause_Info :=
                    Use_Clause_Vectors.Nth_Element (R.Syms.Use_Clauses, I);
               begin
                  exit when Other.Region = Info.Region
                    and then Other.Source_Pos = Info.Source_Pos;
                  Lists.Append (Result, With_Use_Marker (Other.Clause));
                  Lists.Append (Result, Other.Clause);
               end;
            end loop;
         end if;
         R := Next_For_Lookup (R);
      end loop;
      return Result;
   end Clauses_Before;

   function Package_In_Used
     (Info : Use_Clause_Info; Strs : Str_Array) return Sym_Ptr;
   --  Strs is the name in the clause Info, followed by "*".  Return the symbol
   --  of the package if it is within one that an earlier use clause names, as
   --  far as Used has been set for that one, or null.

   function Package_In_Used
     (Info : Use_Clause_Info; Strs : Str_Array) return Sym_Ptr
   is
      use type Use_Clause_Vectors.Elem_Index;
      use type Source_Positions.Source_Position;
      R : Region_Ptr := Info.Region;
      Sym : Sym_Ptr;
   begin
      while R /= null loop
         if R.Syms /= null then
            for I in 1 .. Use_Clause_Vectors.Num_Elements
              (R.Syms.Use_Clauses)
            loop
               declare
                  Other : constant Use_Clause_Info :=
                    Use_Clause_Vectors.Nth_Element (R.Syms.Use_Clauses, I);
                  Next : Region_Ptr := Other.Used;
               begin
                  exit when Other.Region = Info.Region
                    and then Other.Source_Pos = Info.Source_Pos;
                  for J in Strs'First .. Strs'Last - 1 loop
                     exit when Next = null or else Next.Syms = null;
                     Sym := Lookup_In_Region (Next, Strs (J));
                     while Sym /= null
                       and then (Sym.Kind /= Module_Sym_Kind
                                 or else Sym.Nested_Region = null)
                     loop
                        Sym := Next_Homonym_In_Region (Sym);
                     end loop;
                     Next := (if Sym = null then null else Sym.Nested_Region);
                  end loop;
                  if Next /= null and then Next /= Other.Used then
                     return Sym;
                  end if;
               end;
            end loop;
         end if;
         R := Next_For_Lookup (R);
      end loop;
      return null;
   end Package_In_Used;

   procedure Find_Used_Packages
     (Import_Clauses : Lists.List; Region : Region_Ptr);
   --  Set the component Used of the use clauses in Region and the regions
   --  around it, as far as the packages are known already

   procedure Find_Used_Packages
     (Import_Clauses : Lists.List; Region : Region_Ptr)
   is
      use type Use_Clause_Vectors.Elem_Index;
   begin
      if Region = null then
         return;
      end if;
      Find_Used_Packages (Import_Clauses, Next_For_Lookup (Region));
      --  A clause can depend on those of the outer regions
      if Region.Syms = null then
         return;
      end if;
      for I in 1 .. Use_Clause_Vectors.Num_Elements
        (Region.Syms.Use_Clauses)
      loop
         declare
            Info : Use_Clause_Info :=
              Use_Clause_Vectors.Nth_Element (Region.Syms.Use_Clauses, I);
         begin
            if Info.Used = null and then Info.Region.Index <= Region.Index
            then
               declare
                  Before : constant Lists.List :=
                    Clauses_Before (Info, Import_Clauses);
                  Sym : Sym_Ptr;
               begin
                  Info.Used := Used_Package
                    (With_Use_Marker (Info.Clause), Info.Region, Before);
                  if Info.Used = null then
                     Info.Used :=
                       Used_Package (Info.Clause, Info.Region, Before);
                  end if;
                  if Info.Used = null then
                     Sym := Package_In_Used (Info, Name_Strings (Info.Clause));
                     if Sym /= null and then Sym.Nested_Region.Syms /= null
                       and then not Region_Encloses_Region
                         (Encloser => Sym.Nested_Region,
                          Enclosed => Info.Region)
                     then
                        Info.Used := Sym.Nested_Region;
                     end if;
                  end if;
               end;
               if Info.Used /= null then
                  Use_Clause_Vectors.Set_Nth_Element
                    (Region.Syms.Use_Clauses, I, Info);
               end if;
            end if;
         end;
      end loop;
   end Find_Used_Packages;

   procedure Check_Use_Clause
     (Region : Region_Ptr; Clause : Trees.Optional_Tree;
      Source_Pos : Source_Positions.Source_Position)
   is
      function Lower (Str : Strings.U_String) return String is
        (Ada.Characters.Handling.To_Lower (Strings.To_String (Str)));

      function Is_Withed
        (Used : Str_Array; Imports : Lists.List) return Boolean;
      --  Return True if a with clause makes the library unit visible that
      --  Used, which ends with "*", names or that contains it

      function Is_Withed
        (Used : Str_Array; Imports : Lists.List) return Boolean is
      begin
         if Lower (Used (Used'First)) in "standard" | "ascii" | "a2x" then
            return True;
         end if;
         for I in 1 .. Lists.Length (Imports) loop
            declare
               use type Strings.U_String;
               Strs : constant Str_Array :=
                 Name_Strings (Lists.Nth_Element (Imports, I));
            begin
               if Strs'Length > 0 and then Strs (Strs'Last) /= Star_Str
                 and then
                   (for all J in 0 .. Integer'Min
                      (Strs'Length, Used'Length - 1) - 1 =>
                        Lower (Strs (Strs'First + J)) =
                          Lower (Used (Used'First + J)))
               then
                  return True;
               end if;
            end;
         end loop;
         return False;
      end Is_Withed;

      Imports : constant Lists.List := Innermost_Import_Clauses (Region);
      Before : constant Lists.List := Clauses_Before
        ((Clause => Clause, Source_Pos => Source_Pos, Region => Region,
          Used => null), Imports);
      Strs : constant Str_Array := Name_Strings (Clause);

      function Is_Type (Sym : Sym_Ptr) return Boolean is
        (Sym /= null and then Not_Null (Sym.Definition)
         and then Tree_Ptr_Of (Sym.Definition).all in Module.Tree
         and then Module.Tree (Tree_Ptr_Of (Sym.Definition).all)
           .Treat_As_Type);

      Local : Sym_Ptr := Used_Package_Sym
        (With_Use_Marker (Clause), Region, Before);
   begin
      if Local = null then
         Find_Used_Packages (Imports, Region);
         Local := Package_In_Used
           ((Clause => Clause, Source_Pos => Source_Pos, Region => Region,
             Used => null), Strs);
      end if;
      if Local /= null and then not Is_Type (Local) then
         null;
      elsif Is_Type (Local)
        or else Used_Package_Sym (Clause, Region, Before) = null
      then
         Semantics.Sem_Error
           ('"' & Subtree_Image (Semantics.Prefix (Clause)) & '"'
            & " is not the name of a package that is visible here"
            & Spelling_Hint (Region, Strs (Strs'First)),
            Src_Pos => Trees.Find_Source_Pos (Clause));
      elsif Lookup_Standalone_Item
          (Library_Region, Semantics.Prefix (Clause)) /= null
        and then not Is_Withed (Strs, Imports)
      then
         Semantics.Sem_Error
           ("There is no with clause for "
            & Subtree_Image (Semantics.Prefix (Clause)),
            Src_Pos => Trees.Find_Source_Pos (Clause));
      end if;
   end Check_Use_Clause;

   function Is_After_Use
     (Pos : Source_Positions.Source_Position) return Boolean is
   --  Return True if Pos comes after Use_Clause_Position, in the same file
      use type Source_Positions.Line_Number;
      use type Source_Positions.Column_Number;
      use type Strings.U_String_Index;
   begin
      return Use_Clause_Position.Line > 0
        and then Pos.File = Use_Clause_Position.File
        and then
          (Pos.Line > Use_Clause_Position.Line
           or else (Pos.Line = Use_Clause_Position.Line
                    and then Pos.Col > Use_Clause_Position.Col));
   end Is_After_Use;

   package Used_Vectors is new PSC.Vectors (Region_Ptr);

   procedure Collect_Used_Packages
     (Import_Clauses : Lists.List; Orig_Region : Region_Ptr;
      Packages : in out Used_Vectors.Vector);
   --  Add the packages to Packages for which there is a use clause that
   --  applies to a name in Orig_Region, RM 8.4 (6).  The Import_Clauses are
   --  those of the unit.

   procedure Collect_Used_Packages
     (Import_Clauses : Lists.List; Orig_Region : Region_Ptr;
      Packages : in out Used_Vectors.Vector)
   is
      use type Use_Clause_Vectors.Elem_Index;
      use type Used_Vectors.Elem_Index;

      procedure Add (Used : Region_Ptr);
      --  Add it, unless it is null or there already, or encloses Orig_Region

      procedure Add (Used : Region_Ptr) is
         Index : Used_Vectors.Elem_Index;
      begin
         if Used = null
           or else Region_Encloses_Region
             (Encloser => Used, Enclosed => Orig_Region)
         then
            return;
         end if;
         for I in 1 .. Used_Vectors.Num_Elements (Packages) loop
            if Used_Vectors.Nth_Element (Packages, I).Syms = Used.Syms then
               return;
            end if;
         end loop;
         Used_Vectors.Add_Element (Packages, Used, Index);
      end Add;

      R : Region_Ptr := Orig_Region;
   begin
      Find_Used_Packages (Import_Clauses, Orig_Region);
      while R /= null loop
         if R.Syms /= null then
            for I in 1 .. Use_Clause_Vectors.Num_Elements
              (R.Syms.Use_Clauses)
            loop
               declare
                  Info : constant Use_Clause_Info :=
                    Use_Clause_Vectors.Nth_Element (R.Syms.Use_Clauses, I);
               begin
                  --  A package and its body share Syms.  A clause in the
                  --  declaration applies to the body, but not vice versa.
                  if Info.Region.Index <= R.Index
                    and then not Is_After_Use (Info.Source_Pos)
                  then
                     Add (Info.Used);
                  end if;
               end;
            end loop;
         end if;
         R := Next_For_Lookup (R);
      end loop;

      for I in 1 .. Lists.Length (Import_Clauses) loop
         Add (Used_Package
           (Lists.Nth_Element (Import_Clauses, I), Orig_Region,
            Clauses => Import_Clauses));
      end loop;
   end Collect_Used_Packages;

   function Is_Used_Package
     (Region, From : Region_Ptr; Pos : Source_Positions.Source_Position)
      return Boolean
   is
      use type Used_Vectors.Elem_Index;
      Old_Position : constant Source_Positions.Source_Position := Use_Position;
      Old_Clause_Position : constant Source_Positions.Source_Position :=
        Use_Clause_Position;
      Packages : Used_Vectors.Vector;
   begin
      Use_Position := Pos;
      Use_Clause_Position := Pos;
      Collect_Used_Packages
        (Innermost_Import_Clauses (From), From, Packages);
      Use_Position := Old_Position;
      Use_Clause_Position := Old_Clause_Position;
      return
        (for some I in 1 .. Used_Vectors.Num_Elements (Packages) =>
           Used_Vectors.Nth_Element (Packages, I).Syms = Region.Syms);
   end Is_Used_Package;

   function Lookup_In_Used_Packages
     (Str : Strings.U_String; Import_Clauses : Lists.List;
      Orig_Region : Region_Ptr; After : Sym_Ptr) return Sym_Ptr;
   --  Return the first symbol named Str that the use clauses that apply in
   --  Orig_Region make visible, or if After is not null, the one that
   --  follows it.  The declarations of all of the packages are visible if
   --  they are subprograms.  Otherwise there can be only one, since
   --  homographs hide each other, RM 8.4 (11).

   function Lookup_In_Used_Packages
     (Str : Strings.U_String; Import_Clauses : Lists.List;
      Orig_Region : Region_Ptr; After : Sym_Ptr) return Sym_Ptr
   is
      use type Used_Vectors.Elem_Index;

      function Is_Formal (Sym : Sym_Ptr) return Boolean is
        (Not_Null (Sym.Definition)
         and then Tree_Ptr_Of (Sym.Definition).Is_Formal_Param);

      function First_In
        (Used : Region_Ptr; Want_Formals : Boolean) return Sym_Ptr;
      --  Return the first symbol named Str in Used, if the name is declared
      --  (at least once) in the visible part, or is that of a child unit.
      --  If all of them stand for formal parameters of an instance, then
      --  return null unless Want_Formals.

      function First_In
        (Used : Region_Ptr; Want_Formals : Boolean) return Sym_Ptr
      is
         First : Sym_Ptr := Lookup_In_Region (Used, Str, Orig_Region);
         Sym : Sym_Ptr;
         Oldest : Sym_Ptr;
      begin
         if First /= null and then First.Kind = Module_Sym_Kind
           and then First.Nested_Region /= null
           and then First.Nested_Region.Syms = Used.Syms
         then
            --  In an instance, the name of the generic unit is its own name
            First := Next_Homonym_In_Region (First);
         end if;
         Sym := First;
         while not Want_Formals and then Sym /= null
           and then Is_Formal (Sym)
         loop
            Sym := Next_Homonym_In_Region (Sym);
         end loop;
         if Sym = null then
            return null;
         end if;
         Sym := First;
         Oldest := First;
         while Sym /= null loop
            Oldest := Sym;
            Sym := Next_Homonym_In_Region (Sym);
         end loop;
         return
           (if Oldest /= null
              and then
                (Is_Visible_Outside (Oldest)
                 or else
                   (First.Kind in Module_Sym_Kind | Operation_Sym_Kind
                    and then not Lists.Is_Empty (First.Import_Clauses)))
            then First else null);
      end First_In;

      Packages : Used_Vectors.Vector;
      Found : Sym_Ptr;
      Result : Sym_Ptr;
      Found_After : Boolean := False;
      Want_Formals : Boolean := True;
      --  The formal parameters only count if there is nothing else.  They are
      --  needed in an instance with a use clause for a formal package, whose
      --  actual is an ordinary instance; RM 12.7 (10).
   begin
      Collect_Used_Packages (Import_Clauses, Orig_Region, Packages);
      for I in 1 .. Used_Vectors.Num_Elements (Packages) loop
         if First_In (Used_Vectors.Nth_Element (Packages, I),
                      Want_Formals => False) /= null
         then
            Want_Formals := False;
            exit;
         end if;
      end loop;

      for I in 1 .. Used_Vectors.Num_Elements (Packages) loop
         Found := First_In
           (Used_Vectors.Nth_Element (Packages, I), Want_Formals);
         if Found = null then
            null;
         elsif After = null then
            if Result = null then
               Result := Found;
            elsif Found.Kind not in Operation_Sym_Kind | Literal_Sym_Kind
              or else Result.Kind not in Operation_Sym_Kind | Literal_Sym_Kind
            then
               --  They hide each other
               return null;
            end if;
         elsif Found_After then
            return (if Found.Kind = Operation_Sym_Kind then Found else null);
         else
            while Found /= null loop
               if Found = After then
                  if Found.Kind /= Operation_Sym_Kind then
                     return null;  --  Not overloadable
                  end if;
                  Found_After := True;
                  exit;
               end if;
               Found := Next_Homonym_In_Region (Found);
            end loop;
         end if;
      end loop;
      return Result;
   end Lookup_In_Used_Packages;

   function Is_Standard_Import (Import_Clause : Optional_Tree) return Boolean is
   --  Return True if Import_Clause is "Standard.*"
      Strs : constant Str_Array := Name_Strings (Import_Clause);
   begin
      return Strs'Length = 2
        and then Strings.To_String (Strs (Strs'First)) = "Standard"
        and then Strings.To_String (Strs (Strs'Last)) = "*";
   end Is_Standard_Import;

   function Is_Visible_Outside (Sym : Sym_Ptr) return Boolean is
     (Sym.Index <= Sym.Enclosing_Region.Syms.Num_Visible
      and then (Is_Null (Sym.Definition)
                or else not Tree_Ptr_Of (Sym.Definition).From_Private_Part));

   function Is_Strict_Ada_Region (Region : Region_Ptr) return Boolean is
   --  Return True if Region is within a unit parsed as strict Ada, which
   --  is marked by an explicit import of "Standard.*".
      Import_Clauses : constant Lists.List :=
        Innermost_Import_Clauses (Region);
   begin
      for I in 1 .. Lists.Length (Import_Clauses) loop
         if Is_Standard_Import (Lists.Nth_Element (Import_Clauses, I)) then
            return True;
         end if;
      end loop;
      return False;
   end Is_Strict_Ada_Region;

   function Is_In_Standard_Library (Region : Region_Ptr) return Boolean is
   --  Return True if Region is within a unit of the hierarchy with the
   --  standard library prefix (e.g. A2X.Core.Integers)
      Next : Region_Ptr := Region;
      Prefix : constant Strings.U_String :=
        Strings.String_Lookup (Languages.Standard_Library_Prefix);
      Outermost : Strings.U_String := Strings.Null_U_String;
      use type Strings.U_String;
   begin
      while Next /= null loop
         if Next.Associated_Symbol /= null
           and then Next.Associated_Symbol.Str /= Strings.Null_U_String
         then
            Outermost := Next.Associated_Symbol.Str;
         end if;
         Next := Next.Enclosing_Region;
      end loop;
      return Outermost = Prefix;
   end Is_In_Standard_Library;

   function Lookup_In_Imports
     (Str : Strings.U_String;
      Orig_Region : Region_Ptr;
      After : Sym_Ptr := null)
      return Sym_Ptr
   is
   --  Lookup Str in symbols made directly visible by imports.
   --  In strict Ada, a declaration in package Standard hides those from use
   --  clauses, unless both are overloadable (RM 8.4(11)), and nothing else is
   --  directly visible.  Elsewhere, names in the core
   --  library hide those in package Standard, which the library itself
   --  does not see.
   --  If After is not null, return the symbol that follows it, which can
   --  exist only in strict Ada.
      Import_Clauses : constant Lists.List :=
        Innermost_Import_Clauses (Orig_Region);
      Is_Strict : constant Boolean := Is_Strict_Ada_Region (Orig_Region);
      Used : Lists.List := Import_Clauses;
      Result : Sym_Ptr;
   begin
      if Is_Strict then
         Used := Lists.Empty_List;
         for I in 1 .. Lists.Length (Import_Clauses) loop
            declare
               Clause : constant Optional_Tree :=
                 Lists.Nth_Element (Import_Clauses, I);
            begin
               if not Is_Standard_Import (Clause) then
                  Lists.Append (Used, Clause);
               end if;
            end;
         end loop;
      end if;

      if Is_Strict then
         if After = null and then not Is_In_Standard_Library (Orig_Region) then
            Init_Standard_Imports;
            Result := Lookup_In_Import_Clauses
              (Str, Package_Standard_Clauses, Orig_Region);
            if Result /= null and then Result.Kind /= Operation_Sym_Kind then
               return Result;
            end if;
         end if;
         Result := Lookup_In_Used_Packages (Str, Used, Orig_Region, After);
      elsif After = null then
         Result := Lookup_In_Import_Clauses (Str, Used, Orig_Region);
      end if;
      if Result /= null or else After /= null then
         return Result;
      end if;

      --  Look up in standard import clauses
      Init_Standard_Imports;
      if not Is_Strict then
         Result := Lookup_In_Import_Clauses
           (Str, Standard_Import_Clauses, Orig_Region);
      end if;

      if Result = null and then Languages.Language in Languages.Ada_Ish
        and then not Is_In_Standard_Library (Orig_Region)
      then
         Result := Lookup_In_Import_Clauses
           (Str, Package_Standard_Clauses, Orig_Region);
      end if;
      return Result;
   end Lookup_In_Imports;

   function Origin_Of_Lookup
     (Starting_Region : Region_Ptr; Str : Strings.U_String) return Region_Ptr
   is
      Result : Region_Ptr := Starting_Region;
      Name : constant String := Strings.To_String (Str);
   begin
      if Name'Length > 1 and then Name (Name'First) = '!'
        and then Name (Name'First + 1) /= '!'
      then
         while Result /= null and then Result.Lookup_Parent = null loop
            Result := Result.Enclosing_Region;
         end loop;
         if Result /= null then
            Result := Result.Enclosing_Region;
         end if;
      end if;
      return Result;
   end Origin_Of_Lookup;

   function Lookup_Next_In_Region_Chain
     (Starting_Region : Region_Ptr;
      Str : Strings.U_String;
      Orig_Region : Region_Ptr;
      Last_Region : Region_Ptr)
      return Sym_Ptr
   is
      --  Lookup next string in given chain of regions.
      --  Return first symbol found, or null if no symbol found.
      --  Orig_Region indicates where lookup originated.
      --  Last_Region indicates where prior symbol was found.
      --  If no symbols found in enclosing regions, look in imported
      --  regions as well, presuming Last_Region is not itself an
      --  imported region (as determined by whether or not it is in the
      --  chain of regions starting at Orig_Region).
      Next_Region : Region_Ptr := Starting_Region;
      Name : constant String := Strings.To_String (Str);
   begin
      if Name'Length > 1 and then Name (Name'First) = '!' then
         if Name (Name'First + 1) = '!' then
            return Direct_Symbols.Nth_Element (Direct_Table,
              Direct_Symbols.Elem_Index'Value
                (Name (Name'First + 2 .. Name'Last)));
         end if;
         Next_Region := Origin_Of_Lookup (Starting_Region, Str);
         if Next_Region = null then
            return null;
         end if;
         return Lookup_Next_In_Region_Chain
           (Next_Region, Strings.String_Lookup
              (Name (Name'First + 1 .. Name'Last)),
            Orig_Region => Next_Region,
            Last_Region => Next_Region);
      end if;

      while Next_Region /= null loop
         declare
            Result : constant Sym_Ptr := Lookup_In_Region
              (Next_Region, Str, Orig_Region => Orig_Region);
         begin
            if Result /= null then
               --  Found visible item in this region
               return Result;
            end if;

            Next_Region := Next_For_Lookup (Next_Region);
         end;
      end loop;

      --  Not found in chain of regions.
      if Orig_Region /= null
        and then Region_Is_In_Lookup_Chain
           (Encloser => Last_Region,
            Enclosed => Orig_Region)
      then
         --  Consider names made directly visible by import clauses,
         --  but only if Last_Region is same as, or enclosing
         --  Orig_Region.
         return Lookup_In_Imports (Str, Orig_Region);
      else
         --  Give up now
         return null;
      end if;

   end Lookup_Next_In_Region_Chain;

   function Lookup_Symbol_In_Region
     (Specified_Region : Region_Ptr;
      Str : Strings.U_String)
      return Sym_Index is
   --  Look up in region's symbol table, if any.
   --  Return No_Sym_Index if no symbol table created yet.
   begin
      if Specified_Region = null or else Specified_Region.Syms = null then
         return No_Sym_Index;
      else
         return Lookup_Symbol (Specified_Region.Syms.Local_Symbol_Table, Str);
      end if;
   end Lookup_Symbol_In_Region;

   ------- Visible Subprograms ----------

   function Spelling_Hint
     (Region : Region_Ptr; Str : Strings.U_String;
      Is_Selector : Boolean := False) return String
   is
      function Lower (S : String) return String
        renames Ada.Characters.Handling.To_Lower;

      Name : constant String := Lower (Strings.To_String (Str));
      Best : Strings.U_String := Strings.Null_U_String;
      Best_Distance : Natural := Natural'Last;

      procedure Try (S : String);
      --  Note S if it is closer than any before

      procedure Try (S : String) is
         Distance : Natural;
      begin
         if Spelling.Is_Close (Name, Lower (S)) then
            Distance := Spelling.Distance (Name, Lower (S));
            if Distance < Best_Distance then
               Best_Distance := Distance;
               Best := Strings.String_Lookup (S);
            end if;
         end if;
      end Try;

      procedure Try_Region (R : Region_Ptr; Last : Sym_Index);
      --  Look at the first symbols of the region, up to Last

      procedure Try_Region (R : Region_Ptr; Last : Sym_Index) is
      begin
         if R = null or else R.Syms = null then
            return;
         end if;
         for I in 1 .. Sym_Index'Min (Last, Num_Symbols_In_Region (R)) loop
            declare
               S : constant String :=
                 Strings.To_String (Nth_Symbol_In_Region (R, I).Str);
            begin
               --  Skip the names that we made up
               if S'Length > 0
                 and then S (S'First) /= '_'
                 and then (for all I in S'Range =>
                             S (I) in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
                               | '_'
                             or else (S (I) = '@' and then I = S'First))
               then
                  Try (S);
               end if;
            end;
         end loop;
      end Try_Region;

      Clauses : constant Lists.List := Innermost_Import_Clauses (Region);
      R : Region_Ptr := Region;
      Sym : Sym_Ptr;
      First_Found : Region_Ptr;
      Packages : Used_Vectors.Vector;
      use type Strings.U_String;
      use type Used_Vectors.Elem_Index;
   begin
      if Is_Selector then
         Try_Region (Region, Sym_Index'Last);
      else
         Collect_Used_Packages (Clauses, Region, Packages);
         for I in 1 .. Used_Vectors.Num_Elements (Packages) loop
            R := Used_Vectors.Nth_Element (Packages, I);
            Sym := Lookup_In_Region (R, Str);
            if Sym = null or else not Is_Visible_Outside (Sym)
              or else R.Associated_Symbol = null
              or else (Not_Null (Sym.Definition)
                       and then Tree_Ptr_Of (Sym.Definition).Is_Formal_Param)
              or else (Sym.Nested_Region /= null
                       and then Sym.Nested_Region.Syms = R.Syms)
            then
               null;
            elsif First_Found = null then
               First_Found := R;
            else
               return "; there are use clauses for both "
                 & Strings.To_String (First_Found.Associated_Symbol.Str)
                 & " and " & Strings.To_String (R.Associated_Symbol.Str)
                 & ", so neither declaration is visible";
            end if;
         end loop;
         R := Region;
         while R /= null and then R.Kind /= Library_Region_Kind loop
            Try_Region (R, Sym_Index'Last);
            R := Next_For_Lookup (R);
         end loop;

         for I in 1 .. Lists.Length (Clauses) loop
            declare
               Clause : constant Optional_Tree :=
                 Lists.Nth_Element (Clauses, I);
               Strs : constant Str_Array := Name_Strings (Clause);
            begin
               if Strs'Length = 0 then
                  null;
               elsif Strs (Strs'Last) /= Star_Str then
                  Try (Strings.To_String (Strs (Strs'First)));
                  Sym := Lookup_Standalone_Item (Library_Region, Clause);
                  if Sym /= null and then Sym.Kind = Module_Sym_Kind
                    and then not Region_Encloses_Region
                      (Encloser => Sym.Nested_Region, Enclosed => Region)
                  then
                     Sym := Lookup_In_Region (Sym.Nested_Region, Str);
                     while Sym /= null
                       and then Next_Homonym_In_Region (Sym) /= null
                     loop
                        --  Find the first declaration, not a body
                        Sym := Next_Homonym_In_Region (Sym);
                     end loop;
                     if Sym /= null
                       and then Is_Visible_Outside (Sym)
                     then
                        --  The name is right
                        return "; there is one in "
                          & Subtree_Image (Clause)
                          & ", but no use clause for it";
                     end if;
                  end if;
               end if;
            end;
         end loop;

         for I in 1 .. Used_Vectors.Num_Elements (Packages) loop
            R := Used_Vectors.Nth_Element (Packages, I);
            Try_Region (R, R.Syms.Num_Visible);
         end loop;

         Sym := Lookup_Standalone_Item
           (Library_Region, Identifier.Make (Standard_Str));
         if Sym /= null then
            Try_Region (Sym.Nested_Region, Sym_Index'Last);
         end if;

         Try ("True");
         Try ("False");
         for Word of Strings.Tokenize (Spelling.Ada_Reserved_Words) loop
            Try (Strings.To_String (Word));
         end loop;
      end if;

      if Best = Strings.Null_U_String then
         return "";
      end if;
      return "; did you mean " & '"'
        & (if Strings.To_String (Best) (1) = '@'
           then Strings.To_String (Best)
                  (2 .. Strings.To_String (Best)'Last)
           else Strings.To_String (Best)) & '"' & "?";
   end Spelling_Hint;

   function Enclosing_Module_Full_Name (Op_Sym : Sym_Ptr;
     Separator : String := Languages.Module_Name_Separator)
     return Strings.U_String is
   --  Return U_String for full name of module, with
   --  Languages.Module_Name_Separator (e.g. "::") separating names
   --  by default.
      Reg : Symbols.Region_Ptr := Op_Sym.Enclosing_Region;
      use type Strings.U_String;
   begin
      while Reg /= null and then Reg.Kind /= Library_Region_Kind loop
         if Reg.Associated_Symbol /= null
           and then Reg.Associated_Symbol.Str /= Strings.Null_U_String
         then
            --  Found a named enclosing region; return its full name.
            if Reg.Associated_Symbol.Full_Name /= Strings.Null_U_String then
               --  Full name is pre-computed
               return Reg.Associated_Symbol.Full_Name;
            else
               --  Need to compute full name now
               return Strings.String_Lookup
                 (Sym_Full_Name (Reg.Associated_Symbol, Separator));
            end if;
         end if;
         --  Ignore unnamed regions
         Reg := Reg.Enclosing_Region;
      end loop;
      --  No named enclosing module
      return Strings.Null_U_String;
   end Enclosing_Module_Full_Name;

   function Name_And_Index (Sym : Sym_Ptr) return String is
   --  Return the name of Sym.  If it is the definition of an operation,
   --  add "#2" for the second definition in the region with that name,
   --  "#3" for the third, etc.

      function Is_Operation_Def (S : Sym_Ptr) return Boolean is
        (Not_Null (S.Definition)
         and then Tree_Ptr_Of (S.Definition).all in Operation.Tree'Class
         and then Operation.Tree (Tree_Ptr_Of (S.Definition).all).Is_Def);

      Name : constant String := Sym_Name (Sym);
      Prior_Sym : Sym_Ptr;
      Index : Positive := 1;
   begin
      if Sym /= null and then Is_Operation_Def (Sym) then
         Prior_Sym := Next_Homonym_In_Region (Sym);
         while Prior_Sym /= null loop
            if Is_Operation_Def (Prior_Sym) then
               Index := Index + 1;
            end if;
            Prior_Sym := Next_Homonym_In_Region (Prior_Sym);
         end loop;
      end if;

      if Index = 1 then
         return Name;
      end if;

      declare
         Image : constant String := Positive'Image (Index);
      begin
         return Name & '#' & Image (Image'First + 1 .. Image'Last);
      end;
   end Name_And_Index;

   function Sym_Full_Name (Sym : Sym_Ptr;
     Separator : String := Languages.Module_Name_Separator)
     return String is
   --  Return String for full name of sym, with given separator
   --  (Languages.Module_Name_Separator (e.g. "::") by default)
      Reg : Symbols.Region_Ptr := Sym.Enclosing_Region;
      use type Strings.U_String;
   begin
      if Sym.Full_Name /= Strings.Null_U_String then
         --  See whether already computed
         return Strings.To_String (Sym.Full_Name);
      end if;

      while Reg /= null and then Reg.Kind /= Library_Region_Kind loop
         if Reg.Associated_Symbol /= null
           and then Reg.Associated_Symbol.Str /= Strings.Null_U_String
         then
            return Sym_Full_Name (Reg.Associated_Symbol, Separator) &
              Separator & Name_And_Index (Sym);
         end if;
         --  Ignore unnamed region
         Reg := Reg.Enclosing_Region;
      end loop;

      --  No named enclosing region
      return Name_And_Index (Sym);
   end Sym_Full_Name;

   procedure Compute_Sym_Full_Name (Sym : Sym_Ptr;
     Separator : String := Languages.Module_Name_Separator) is
   --  Compute the full name of the symbol and save for later reference
      use type Strings.U_String;
   begin
      if Sym.Full_Name = Strings.Null_U_String then
         Sym.Full_Name :=
           Strings.String_Lookup (Sym_Full_Name (Sym, Separator));
      end if;
   end Compute_Sym_Full_Name;

   function Sym_Name (Sym : Sym_Ptr) return String is
   --  Return name of symbol, or "null" if Sym is null
   begin
      if Sym = null then
         return "null";
      else
         return Strings.To_String (Sym.Str);
      end if;
   end Sym_Name;

   procedure Add_Symbol (List : in out Symbol_List; Sym : Sym_Ptr) is
   --  Add symbol to list and fill in its Index field.
   begin
      --  Just pass the buck to the Vector routine
      Add_Element (List, Sym, Sym.Index);
   end Add_Symbol;

   procedure Enter_Symbol (Table : in out Symbol_Table; Sym : Sym_Ptr) is
      --  Add symbol to symbol table.  If there is an overloading already
      --  in symbol table, replace preexisting symbol in table and
      --  set Next_Homonym to be index of prior symbol.
      --  Requires: Index field has already been filled in (via Add_Symbol).
      Existing_Sym : Sym_Table_Entry_Ref;
   begin
      --  Add to table unless already there
      Enter_Element (Table, Sym.Str, Sym.Index, Existing_Sym);

      if Existing_Sym /= null then
         --  Already in table
         --  Add to chain of homonyms
         Sym.Next_Homonym := Existing_Sym.all;
         Existing_Sym.all := Sym.Index;
      else
         --  First sym with given Str.
         Sym.Next_Homonym := No_Sym_Index;
      end if;
   end Enter_Symbol;

   function Lookup_Symbol
     (Table : Symbol_Table;
      Str : Strings.U_String)
      return Sym_Index
   is
      --  Return index of most recent symbol added to Table with given
      --  Str as name.
      --  Any homonym can be reached via Next_Homonym field.
      Ref : constant Sym_Table_Entry_Ref := Find_Element (Table, Str);
   begin
      if Ref /= null then
         --  Found
         return Ref.all;
      else
         --  Str not in table
         return No_Sym_Index;
      end if;
   end Lookup_Symbol;

   procedure Add_To_Region (Specified_Region : Region_Ptr; Sym : Sym_Ptr) is
      --  Add symbol to region.  Fill in Index and Next_Homonym fields.
      --  Don't actually enter symbol in hash table
      --  if it's name is the null string.
      use type Strings.U_String;
   begin
      if Specified_Region.Syms = null then
         --  First symbol in region; create symbol table
         Specified_Region.Syms := new Region_Symbols;
      end if;
      Add_Symbol (Specified_Region.Syms.Local_Symbols, Sym);
      if Sym.Str /= Strings.Null_U_String
        and then Sym.Str /= Strings.Empty_U_String
      then
         Enter_Symbol (Specified_Region.Syms.Local_Symbol_Table, Sym);
      end if;

      if Specified_Region.Associated_Symbol /= null then
         --  Pre-compute the full name now that we know there are local symbols
         Compute_Sym_Full_Name (Specified_Region.Associated_Symbol);
      end if;
   end Add_To_Region;

   function Num_Prior_Homonyms (Sym : Sym_Ptr) return Sym_Index is
   --  Return count of number of prior symbols in same region
   --  which this overloads (is a homonym).  Result is 0 if no prior homonyms.
   --  If this sym has a non-null Completion_Of field, it starts from
   --  that symbol.
   --  This ignores syms with Completion_Of non-null.
      Result : Sym_Index := 0;
      Prior_Sym : Sym_Ptr := Next_Homonym_In_Region (Sym);
   begin
      if Sym.Completion_Of /= null then
         --  Start from decl if this is a completion
         Prior_Sym := Next_Homonym_In_Region (Sym.Completion_Of);
      end if;
      while Prior_Sym /= null loop
         if Prior_Sym.Completion_Of = null then
            --  Only count symbols that are not completions of something else
            Result := Result + 1;
         end if;
         Prior_Sym := Next_Homonym_In_Region (Prior_Sym);
      end loop;
      return Result;
   end Num_Prior_Homonyms;

   function Num_Symbols_In_Region (Specified_Region : Region_Ptr)
     return Sym_Index is
   --  Return number of symbols in region symbol table
   begin
      if Specified_Region.Syms = null then
         return 0;
      else
         return Num_Symbols (Specified_Region.Syms.Local_Symbols);
      end if;
   end Num_Symbols_In_Region;

   function Nth_Symbol_In_Region
     (Specified_Region : Region_Ptr;
      Index : Sym_Index)
      return Sym_Ptr is
   --  Retrieve symbol of region at given index.
   begin
      return Nth_Symbol (Specified_Region.Syms.Local_Symbols, Index);
   end Nth_Symbol_In_Region;

   function Lookup_Declared
     (Specified_Region : Region_Ptr;
      Str : Strings.U_String;
      Orig_Region : Region_Ptr := null)
      return Sym_Ptr
   is
   --  Lookup string in specified region.
   --  Return first symbol found, or null if no symbol found.
   --  Orig_Region is used to determine visibility of standalone items.
   --  If null, means all are visible.
      Index : constant Sym_Index :=
        Lookup_Symbol_In_Region (Specified_Region, Str);
   begin
      if Index /= No_Sym_Index then
         declare
            Sym : constant Sym_Ptr :=
              Nth_Symbol_In_Region (Specified_Region, Index);
            Result : constant Sym_Ptr :=
              Apply_Import_Filter (Sym, Orig_Region);
         begin
            if Result /= null then
               return Result;
            else
               return Next_Homonym_In_Region (Sym, Orig_Region);
            end if;
         end;
      end if;
      --  Not found
      return null;
   end Lookup_Declared;

   function Lookup_In_Region
     (Specified_Region : Region_Ptr;
      Str : Strings.U_String;
      Orig_Region : Region_Ptr := null)
      return Sym_Ptr
   is
      Result : constant Sym_Ptr :=
        Lookup_Declared (Specified_Region, Str, Orig_Region);
      Name : constant String := Strings.To_String (Str);
      Suffix : constant String := "@Base";
      Sym : Sym_Ptr;
   begin
      if Result = null and then Name'Length > Suffix'Length
        and then Name (Name'Last - Suffix'Length + 1 .. Name'Last) = Suffix
      then
         --  The unconstrained subtype of a type
         Sym := Lookup_Declared
           (Specified_Region,
            Strings.String_Lookup
              (Name (Name'First .. Name'Last - Suffix'Length)),
            Orig_Region);
         if Sym /= null and then Sym.Kind = Type_Sym_Kind then
            return Semantics.Strict_Ada.Base_Subtype (Sym);
         end if;
      end if;
      return Result;
   end Lookup_In_Region;

   function Next_Homonym_In_Region
     (This_Sym : Sym_Ptr; Orig_Region : Region_Ptr := null) return Sym_Ptr is
   --  Look for next homonym in this region.
   --  Return next homonym if found, or null if no symbol found.
   --  Orig_Region is used to determine visibility of standalone items.
   --  If null, means all are visible.
      Index : Sym_Index := This_Sym.Next_Homonym;
   begin
      while Index /= No_Sym_Index loop
         declare
            Sym : constant Sym_Ptr :=
              Nth_Symbol_In_Region (This_Sym.Enclosing_Region, Index);
            Result : constant Sym_Ptr :=
              Apply_Import_Filter (Sym, Orig_Region);
         begin
            if Result /= null then
               --  This one is visible
               return Result;
            else
               --  Keep looking
               Index := Sym.Next_Homonym;
            end if;
         end;
      end loop;
      --  That's it, no more homonyms in this region
      return null;
   end Next_Homonym_In_Region;

   function Lookup_In_Region_Chain
     (Starting_Region : Region_Ptr;
      Str : Strings.U_String)
      return Sym_Ptr
   is
      --  Lookup string in given chain of regions.
      --  Return first symbol found, or null if no symbol found.
      --  Use symbols made directly visible by Imports as last resort.
   begin
      return Lookup_Next_In_Region_Chain (Starting_Region, Str,
        Orig_Region => Starting_Region,
        Last_Region => Starting_Region);
   end Lookup_In_Region_Chain;

   function Next_Homonym_In_Region_Chain
     (This_Sym : Sym_Ptr;
      Orig_Region : Region_Ptr)
      return Sym_Ptr
   is
      --  Look for next homonym in region chain
      --  Return next homonym if found, or null if no symbol found.
      --  Orig_Region identifies region where lookup started, as this
      --  may determine what "import"ed symbols are visible.
      Next_Sym : constant Sym_Ptr := Next_Homonym_In_Region (This_Sym,
        Orig_Region => Orig_Region);
      use type Strings.U_String;
   begin
      --  NOTE: We use Orig_Region to determine what has been "import"ed.
      if Next_Sym /= null then
         --  There was another homonym in this region
         return Next_Sym;
      elsif This_Sym.Str = Strings.Null_U_String then
         --  Special case of "implicit" module
         return null;
      elsif Orig_Region /= null
        and then not Region_Is_In_Lookup_Chain
           (Encloser => This_Sym.Enclosing_Region,
            Enclosed => Orig_Region)
      then
         --  Stop now, because we must have been looking in an imported region
         --  and we only allow symbols to come from a single imported region
         --  in a given lookup, except in strict Ada.
         return Lookup_In_Imports
           (This_Sym.Str, Orig_Region, After => This_Sym);
      else
         --  Look in enclosing region or imported regions.
         --  NOTE: We are relying on Lookup_Next_In_Region_Chain returning
         --       null if given a null Starting_Region
         return Lookup_Next_In_Region_Chain
                  (Next_For_Lookup (This_Sym.Enclosing_Region),
                   This_Sym.Str,
                   Orig_Region => Orig_Region,
                   Last_Region => This_Sym.Enclosing_Region);
      end if;
   end Next_Homonym_In_Region_Chain;

   function Lookup_Standalone_Item
     (Decl_Region : Region_Ptr;
      Item_Name : Trees.Optional_Tree;
      Region_For_Imports : Region_Ptr := null)
      return Sym_Ptr
   is
      --  Lookup standalone item, possibly of the form "A::B::C"
      --  If Region_For_Imports is non-null, then imports associated
      --  with given region apply to lookup.
      Name_Tree : Trees.Tree'Class renames Tree_Ptr_Of (Item_Name).all;
      Prefix : constant Optional_Tree := Semantics.Prefix (Item_Name);
   begin
      if Not_Null (Prefix) then
         --  Recurse if name is a qualified name
         declare
            Enc_Module : constant Sym_Ptr :=
              Lookup_Standalone_Item
                (Decl_Region,
                 Prefix,
                 Region_For_Imports);
         begin
            if Enc_Module = null then
               --  Not found
               return null;
            elsif Name_Tree in Invocation.Tree then
               --  Prefix of invocation is what we want
               return Enc_Module;
            else
               --  Use enclosing module's region
               return Lookup_In_Region (Enc_Module.Nested_Region,
                 Identifier.Tree
                   (Tree_Ptr_Of (Semantics.Suffix (Item_Name)).all).Str);
            end if;
         end;
      elsif Name_Tree not in Identifier.Tree then
         --  Malformed qualified name
         Semantics.Sem_Error
           (Item_Name, "Not a valid fully-qualified name");
         return null;
      else
         declare
            Str : constant Strings.U_String :=
              Identifier.Tree (Name_Tree).Str;
            Item_Sym : Symbols.Sym_Ptr :=
              Lookup_Next_In_Region_Chain
                (Decl_Region, Str, Orig_Region => Region_For_Imports,
                                   Last_Region => Decl_Region);
            use type Symbols.Sym_Kind_Enum;
         begin
            while Item_Sym /= null
              and then Item_Sym.Kind /= Module_Sym_Kind
              and then Item_Sym.Kind /= Operation_Sym_Kind
            loop
               --  Keep looking for a module/operation with the given name
               Item_Sym := Next_Homonym_In_Region_Chain (Item_Sym,
                 Orig_Region => Region_For_Imports);
            end loop;

            return Item_Sym;
         end;
      end if;
   end Lookup_Standalone_Item;

   function Region_Encloses_Region
     (Encloser : Region_Ptr;
      Enclosed : Region_Ptr)
      return Boolean
   is
      --  Return True if Encloser region matches or encloses Enclosed regions,
      --  treating interface and class defining a module as equivalent.
      Next_Outer : Region_Ptr := Enclosed;
   begin
      if Encloser = null then
         --  Null doesn't match anything
         return False;
      end if;
      while Next_Outer /= null loop
         if Next_Outer = Encloser
           or else (Next_Outer.Syms = Encloser.Syms
                    and then Next_Outer.Syms /= null)
         then
            --  Found a match
            return True;
         end if;

         if Next_Outer.Lookup_Parent /= null
           and then Region_Encloses_Region
             (Encloser, Next_Outer.Lookup_Parent)
         then
            --  This is an instance of a generic unit within Encloser
            return True;
         end if;

         Next_Outer := Next_Outer.Enclosing_Region;
      end loop;
      --  Not an encloser
      return False;
   end Region_Encloses_Region;

   function Region_At_Index (Index : Region_Index) return Region_Ptr is
   --  Return region with given index
      pragma Assert (Index /= No_Region_Index);
   begin
      return Region_Vectors.Nth_Element (Region_Table, Index);
   end Region_At_Index;

   procedure Assign_Region_Index (Region : Region_Ptr) is
   --  Assign unique index to region
      pragma Assert (Region.Index = No_Region_Index);
   begin
      Region_Vectors.Add_Element (Region_Table, Region, Region.Index);
   end Assign_Region_Index;

   Num_Duplicate_Labels : Natural := 0;
   --  Used to make the results of Generate_Unique_Label different

   function Label_At
     (Pos : Source_Positions.Source_Position; Preceding : String)
      return Strings.U_String is
      Line : constant String := Source_Positions.Line_Number'Image (Pos.Line);
      Col : constant String := Source_Positions.Column_Number'Image (Pos.Col);
   begin
      return Strings.String_Lookup
        (Preceding & Line (Line'First + 1 .. Line'Last) & '_'
         & Col (Col'First + 1 .. Col'Last));
   end Label_At;

   function Generate_Unique_Label
     (Pos : Source_Positions.Source_Position;
      Preceding : String;
      Include_File : Boolean := False) return Strings.U_String is
   --  Return a U_String that is a concatenation of "Preceding" and
   --  "[FFFF_]LLLL_CCCC" where "FFFF" is a unique number assigned
   --  to the file, "LLLL" is the line number, and "CCCC" is the column
   --  number.

      --  This image includes a leading space
      Line_Image_Space : constant String :=
         Source_Positions.Line_Number'Image (Pos.Line);
      --  Remove the space
      Line_Image : String renames Line_Image_Space
         (Line_Image_Space'First + 1 .. Line_Image_Space'Last);
      --  Same with Column
      Col_Image_Space : constant String :=
         Source_Positions.Column_Number'Image (Pos.Col);
      Col_Image : String renames Col_Image_Space
         (Col_Image_Space'First + 1 .. Col_Image_Space'Last);
      Result : Strings.U_String;
      use type Strings.U_String;
   begin
      if not Include_File then
         Result := Strings.String_Lookup
                  (Preceding & Line_Image & '_' & Col_Image,
                   Must_Be_New => True);
      else
         declare
            File_Image_Space : constant String :=
              Strings.U_String_Index'Image (Pos.File);
            File_Image : String renames File_Image_Space
              (File_Image_Space'First + 1 .. File_Image_Space'Last);
         begin
            Result := Strings.String_Lookup
              (Preceding & File_Image & '_' & Line_Image & '_' & Col_Image,
               Must_Be_New => True);
         end;
      end if;
      if Result /= Strings.Null_U_String then
         return Result;
      else
         --  Oh dear, not unique, which is normal in an instance of a
         --  generic.  Add a number that has not been used before.
         loop
            Num_Duplicate_Labels := Num_Duplicate_Labels + 1;
            declare
               Count_Image : constant String :=
                 Natural'Image (Num_Duplicate_Labels);
            begin
               Result := Strings.String_Lookup
                 (Preceding & Line_Image & '_' & Col_Image & "__" &
                  Count_Image (Count_Image'First + 1 .. Count_Image'Last),
                  Must_Be_New => True);
            end;
            exit when Result /= Strings.Null_U_String;
         end loop;
         return Result;
      end if;
   end Generate_Unique_Label;

   procedure Reset_Standard_Imports is
   --  When we switch to a new language, we need to
   --  reset the standard imports.
   begin
      Standard_Import_Clauses := Lists.Empty_List;
      Package_Standard_Clauses := Lists.Empty_List;
   end Reset_Standard_Imports;

begin
   --  Assign first region index to the library region
   Assign_Region_Index (Library_Region);
end PSC.Symbols;
