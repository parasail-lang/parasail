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
------------------------------------------------------------------------------

with Ada.Containers.Vectors;

with PSC.Strings;
with PSC.Trees.Binary;
with PSC.Trees.Identifier;
with PSC.Trees.Selection;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Slice_Views is

   use PSC.Symbols;

   type Alias_Info is record
      Alias, View : Sym_Ptr;
   end record;

   package Alias_Vectors is new Ada.Containers.Vectors (Positive, Alias_Info);

   Aliases : Alias_Vectors.Vector;

   function Part (View : Sym_Ptr; Suffix : String) return Sym_Ptr is
     (Lookup_In_Region
        (View.Enclosing_Region,
         Strings.String_Lookup (Strings.To_String (View.Str) & Suffix)));
   --  Return the symbol of S@Whole, for example

   function Declarations (Name, Obj_Type, Slice : Optional_Tree)
     return Lists.List
   is
      Pos : constant Source_Positions.Source_Position :=
        Find_Source_Pos (Slice);
      Value : Invocation.Tree renames
        Invocation.Tree (Tree_Ptr_Of (Slice).all);

      function Part (Suffix : String) return Optional_Tree is
        (Identifier.Make
           (Strings.To_String (Identifier.Tree (Tree_Ptr_Of (Name).all).Str)
            & Suffix, Pos));

      function Declare_Part
        (Name, Obj_Type, Value : Optional_Tree; Is_Ref : Boolean)
         return Optional_Tree is
        (Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Ptr_Of (Name).all),
            Is_Var => False,
            Is_Const => not Is_Ref,
            Is_Ref => Is_Ref,
            Is_Optional => False,
            Obj_Type => Obj_Type,
            Obj_Value => Value));

      function Constant_Part (Suffix, Func : String; Index : Optional_Tree)
        return Optional_Tree is
        (Declare_Part
           (Part (Suffix), Null_Optional_Tree,
            Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Identifier.Make (Func, Pos),
               Operands => Lists.Make ((Part ("@Whole"), Index)),
               Source_Pos => Pos), Is_Ref => False));
   begin
      Any_Views := True;
      return Lists.Make
        ((Declare_Part
            (Part ("@Whole"), Null_Optional_Tree, Value.Prefix,
             Is_Ref => True),
          Constant_Part ("@Range", """slice_range""",
                         Lists.Nth_Element (Value.Operands, 1)),
          Constant_Part ("@First", """slice_first""", Part ("@Range")),
          Constant_Part ("@Last", """slice_last""", Part ("@Range")),
          Declare_Part
            (Name, Obj_Type,
             Invocation.Make
               (Kind => Invocation.General_Invocation,
                Prefix => Part ("@Whole"),
                Operands => Lists.Make
                  ((1 => Binary.Make
                      (Binary.Closed_Interval_Op, Part ("@First"),
                       Part ("@Last"), Source_Pos => Pos))),
                Source_Pos => Pos), Is_Ref => True)));
   end Declarations;

   function Is_View (Decl : Obj_Decl.Tree) return Boolean is
      Value : constant Optional_Tree := Decl.Obj_Value;
   begin
      if not Any_Views or else Is_Null (Value)
        or else Tree_Ptr_Of (Value).all not in Invocation.Tree
      then
         return False;
      end if;
      declare
         Prefix : constant Optional_Tree :=
           Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix;
      begin
         return Not_Null (Prefix)
           and then Tree_Ptr_Of (Prefix).all in Identifier.Tree
           and then Strings.To_String
             (Identifier.Tree (Tree_Ptr_Of (Prefix).all).Str) =
               Strings.To_String (Decl.Name.Str) & "@Whole";
      end;
   end Is_View;

   function Is_Whole (Decl : Obj_Decl.Tree) return Boolean is
      Name : constant String := Strings.To_String (Decl.Name.Str);
   begin
      return Any_Views and then Name'Length > 6
        and then Name (Name'Last - 5 .. Name'Last) = "@Whole";
   end Is_Whole;

   function Is_Constant
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
      Sym : Sym_Ptr;
   begin
      if Is_Null (Name)
        or else Tree_Ptr_Of (Name).all not in Identifier.Tree | Selection.Tree
      then
         return False;
      end if;
      Sym := Strict_Ada.Name_Symbol (Name, From);
      return Sym /= null and then Not_Null (Sym.Definition)
        and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
        and then Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Is_Const
        and then not Strict_Ada.Is_Variable (Name, From);
   end Is_Constant;

   function Is_Slice (Name : Optional_Tree) return Boolean is
     (Tree_Ptr_Of (Name).all in Invocation.Tree
      and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix)
      and then Lists.Length
        (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands) = 1
      and then Strict_Ada.Is_Interval (Lists.Nth_Element
        (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands, 1)));

   procedure Find_Range (T : in out Invocation.Tree; From : Region_Ptr) is
      Sym : Sym_Ptr;
   begin
      if Is_Null (T.Prefix) or else Lists.Length (T.Operands) /= 1
        or else T.Sem_Info /= null
        or else Is_Null (Lists.Nth_Element (T.Operands, 1))
        or else Tree_Ptr_Of (Lists.Nth_Element (T.Operands, 1)).all not in
          Identifier.Tree | Selection.Tree
      then
         return;
      end if;
      Sym := Strict_Ada.Type_Symbol (Lists.Nth_Element (T.Operands, 1), From);
      if Sym = null or else not Strict_Ada.Is_Scalar (Sym)
        or else Strict_Ada.Type_Symbol (T.Prefix, From) /= null
        or else Strict_Ada.Extended_Type (T.Prefix, From) = null
      then
         return;
      end if;
      T.Operands := Lists.Make ((1 => Binary.Make
        (Binary.Closed_Interval_Op,
         Strict_Ada.Bound_Or_Base (Sym, "First", From, T.Source_Pos),
         Strict_Ada.Bound_Or_Base (Sym, "Last", From, T.Source_Pos),
         Source_Pos => T.Source_Pos)));
   end Find_Range;

   procedure Find_Range (Name : Optional_Tree; From : Region_Ptr) is
   begin
      if Not_Null (Name) and then Tree_Ptr_Of (Name).all in Invocation.Tree
      then
         Find_Range (Invocation.Tree (Tree_Ptr_Of (Name).all), From);
      end if;
   end Find_Range;

   function Sliced_Array (Name : Optional_Tree) return Optional_Tree is
     (if Is_Slice (Name)
      then Sliced_Array (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix)
      else Strict_Ada.Unresolved_Copy (Name));

   function Find (Name : Optional_Tree; From : Region_Ptr) return Sym_Ptr is
      Sym, Whole : Sym_Ptr;
   begin
      if not Any_Views or else Is_Null (Name)
        or else Tree_Ptr_Of (Name).all not in
          Identifier.Tree | Selection.Tree
      then
         return null;
      end if;
      Sym := Strict_Ada.Name_Symbol (Name, From);
      if Sym = null or else Is_Null (Sym.Definition)
        or else Tree_Ptr_Of (Sym.Definition).all not in Obj_Decl.Tree
      then
         return null;
      end if;
      for Info of Aliases loop
         if Info.Alias = Sym then
            return Info.View;
         end if;
      end loop;
      Whole := Part (Sym, "@Whole");
      if Whole = null
        or else not Strict_Ada.Is_Variable
          (Strict_Ada.Reference_To (Whole, From, Find_Source_Pos (Name)),
           From)
      then
         return null;
      end if;
      return Sym;
   end Find;

   procedure Add_Alias (Alias, View : Sym_Ptr) is
   begin
      Aliases.Append ((Alias, View));
   end Add_Alias;

   function Reference
     (View : Sym_Ptr; Suffix : String; From : Region_Ptr;
      Pos : Source_Positions.Source_Position) return Optional_Tree is
     (Strict_Ada.Reference_To (Part (View, Suffix), From, Pos));

   function Whole_Slice
     (View : Sym_Ptr; From : Region_Ptr;
      Pos : Source_Positions.Source_Position) return Optional_Tree is
     (Invocation.Make
        (Kind => Invocation.General_Invocation,
         Prefix => Reference (View, "@Whole", From, Pos),
         Operands => Lists.Make
           ((1 => Binary.Make
               (Binary.Closed_Interval_Op,
                Reference (View, "@First", From, Pos),
                Reference (View, "@Last", From, Pos), Source_Pos => Pos))),
         Source_Pos => Pos));

   procedure Expand (T : in out Invocation.Tree; From : Region_Ptr) is
      View : Sym_Ptr;

      function Func (Name : String; Operands : Lists.List)
        return Optional_Tree is
        (Strict_Ada.Call
           (Identifier.Make (Name, T.Source_Pos), Operands, T.Source_Pos));

      function Ref (Suffix : String) return Optional_Tree is
        (Reference (View, Suffix, From, T.Source_Pos));

      function Checked (Index : Optional_Tree) return Optional_Tree is
      --  Return Index, which is a range or not, with a check
      begin
         if not Strict_Ada.Is_Interval (Index) then
            return Func ("""slice_index""", Lists.Make
              ((Ref ("@Whole"), Ref ("@Range"), Index)));
         end if;
         --  TBD: The lower bound is evaluated twice
         return Binary.Make
           (Binary.Closed_Interval_Op,
            Binary.Tree (Tree_Ptr_Of (Index).all).Left_Operand,
            Func ("""slice_end""", Lists.Make
              ((Ref ("@Whole"), Ref ("@Range"),
                Strict_Ada.Unresolved_Copy
                  (Binary.Tree (Tree_Ptr_Of (Index).all).Left_Operand),
                Binary.Tree (Tree_Ptr_Of (Index).all).Right_Operand))),
            Source_Pos => Find_Source_Pos (Index));
      end Checked;
   begin
      if Is_Null (T.Prefix) then
         return;
      end if;
      Find_Range (T, From);
      if Is_Slice (T.Prefix) and then Lists.Length (T.Operands) = 1
        and then not Strict_Ada.Is_Interval (Lists.Nth_Element (T.Operands, 1))
      then
         declare
            Slice : Invocation.Tree renames
              Invocation.Tree (Tree_Ptr_Of (T.Prefix).all);
            Object : constant Optional_Tree := Slice.Prefix;
         begin
            if Tree_Ptr_Of (Object).all in Identifier.Tree | Selection.Tree
              and then Slice.Sem_Info = null
              and then Strict_Ada.Extended_Type (Object, From) /= null
              and then Strict_Ada.Is_Array
                (Strict_Ada.Extended_Type (Object, From))
              and then Strict_Ada.Is_Variable (Object, From)
              and then Strict_Ada.Type_Symbol
                (Lists.Nth_Element (T.Operands, 1), From) = null
            then
               T.Operands := Lists.Make
                 ((1 => Func ("""slice_index""", Lists.Make
                     ((Strict_Ada.Unresolved_Copy (Object),
                       Lists.Nth_Element (Slice.Operands, 1),
                       Lists.Nth_Element (T.Operands, 1))))));
               T.Prefix := Object;
            end if;
         end;
         return;
      elsif not Any_Views then
         return;
      elsif Lists.Length (T.Operands) = 1 then
         View := Find (T.Prefix, From);
         if View /= null
           and then Strict_Ada.Type_Symbol
             (Lists.Nth_Element (T.Operands, 1), From) = null
         then
            T.Prefix := Ref ("@Whole");
            T.Operands := Lists.Make
              ((1 => Checked (Lists.Nth_Element (T.Operands, 1))));
            Expand (T, From);  --  S@Whole might be a view as well
         end if;
      elsif Lists.Length (T.Operands) = 3
        and then Tree_Ptr_Of (T.Prefix).all in Identifier.Tree
        and then Strings.To_String
          (Identifier.Tree (Tree_Ptr_Of (T.Prefix).all).Str) = "Set_Slice"
      then
         View := Find (Lists.Nth_Element (T.Operands, 1), From);
         if View /= null then
            T.Operands := Lists.Make
              ((Ref ("@Whole"),
                Checked (Lists.Nth_Element (T.Operands, 2)),
                Lists.Nth_Element (T.Operands, 3)));
            Expand (T, From);
         end if;
      end if;
   end Expand;

   procedure Expand_Name (Name : in out Optional_Tree; From : Region_Ptr) is
      View : constant Sym_Ptr := Find (Name, From);
   begin
      if View /= null then
         Name := Whole_Slice (View, From, Find_Source_Pos (Name));
      end if;
   end Expand_Name;

end PSC.Trees.Semantics.Slice_Views;
