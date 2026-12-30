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

with PSC.Strings;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Selection;
with PSC.Trees.Type_Decl;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Iterator_Views is

   use PSC.Symbols;

   Max_Depth : constant := 20;
   --  Of declarations that refer to each other

   Aspect : constant String := "Iterator_View";

   function Name_From (Str : String) return Optional_Tree is
   --  Return the tree for an expanded name
   begin
      for I in reverse Str'Range loop
         if Str (I) = '.' then
            return Selection.Make
              (Prefix => Name_From (Str (Str'First .. I - 1)),
               Selector => Identifier.Make
                 (Str (I + 1 .. Str'Last),
                  Source_Positions.Null_Source_Position));
         end if;
      end loop;
      return Identifier.Make (Str, Source_Positions.Null_Source_Position);
   end Name_From;

   function Named_Type (Sym : Sym_Ptr) return Sym_Ptr is
   --  Return the type named by the aspect for Sym or for the type of which
   --  Sym is a subtype, or null if there is no such type
      Value : constant Sym_Ptr := Strict_Ada.Find (Sym, Aspect);
   begin
      return
        (if Value = null then null
         else Strict_Ada.Type_Symbol
           (Name_From (Strict_Ada.Aspect_Name (Sym, Aspect)),
            Value.Enclosing_Region));
   end Named_Type;

   function View_Type (Sym : Sym_Ptr) return Sym_Ptr is
     (if Sym = null or else Strict_Ada.Find (Sym, Aspect) = null
        or else Strict_Ada.Crosses_New_Type (Sym, Aspect)
        or else Strict_Ada.Is_Class_Wide_Subtype (Sym)
        or else Problem (Sym) /= ""
      then null
      else Named_Type (Sym));

   ----------------------- Class-wide containers -----------------------

   function Is_Specific_Mark (Mark : Optional_Tree; From : Region_Ptr)
     return Boolean is
   --  Return True if Mark is certain to denote a specific type
     (Not_Null (Mark)
      and then Is_Null (Strict_Ada.Class_Mark (Mark))
      and then Strict_Ada.Type_Symbol (Mark, From) /= null
      and then not Strict_Ada.Is_Class_Wide_Subtype
        (Strict_Ada.Type_Symbol (Mark, From)));

   function Result_Mark (Func : Sym_Ptr) return Optional_Tree is
   --  Return the name of the result subtype, or null
   begin
      if Func = null or else Func.Kind /= Operation_Sym_Kind
        or else Is_Null (Func.Definition)
        or else Tree_Ptr_Of (Func.Definition).all not in Operation.Tree
        or else Lists.Length (Operation.Tree
          (Tree_Ptr_Of (Func.Definition).all).Operation_Outputs) /= 1
      then
         return Null_Optional_Tree;
      end if;
      declare
         Output : Trees.Tree'Class renames Tree_Ptr_Of (Lists.Nth_Element
           (Operation.Tree (Tree_Ptr_Of (Func.Definition).all)
              .Operation_Outputs, 1)).all;
      begin
         return
           (if Output in Param_Decl.Tree
            then Param_Decl.Tree (Output).Param_Type
            else Null_Optional_Tree);
      end;
   end Result_Mark;

   function Designated_Mark (Mark : Optional_Tree) return Optional_Tree is
   --  If Mark is the tree for an access definition, then return the name of
   --  the designated subtype, else null.  See Access_To in ada_strict.y.
      Def : constant Optional_Tree := Qualifier.Unqualified_Tree (Mark);
      Prefix : Optional_Tree;
   begin
      if Is_Null (Def) or else Tree_Ptr_Of (Def).all not in Qualified_Name.Tree
      then
         return Null_Optional_Tree;
      end if;
      Prefix := Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Prefix;
      return
        (if Is_Null (Prefix)
           or else Tree_Ptr_Of (Prefix).all not in Invocation.Tree
           or else Lists.Is_Empty
             (Invocation.Tree (Tree_Ptr_Of (Prefix).all).Operands)
         then Null_Optional_Tree
         else Lists.Nth_Element
           (Invocation.Tree (Tree_Ptr_Of (Prefix).all).Operands, 1));
   end Designated_Mark;

   function Designates_Specific
     (Mark : Optional_Tree; From : Region_Ptr; Depth : Natural := 0)
      return Boolean is
   --  Return True if Mark is certain to be an access type that designates a
   --  specific type
   begin
      if Is_Null (Mark) or else Depth > Max_Depth then
         return False;
      elsif Not_Null (Designated_Mark (Mark)) then
         return Is_Specific_Mark (Designated_Mark (Mark), From);
      end if;
      declare
         Sym : constant Sym_Ptr := Strict_Ada.Type_Symbol
           (Qualifier.Unqualified_Tree (Mark), From);
      begin
         return Sym /= null and then Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Type_Decl.Tree
           and then Designates_Specific
             (Type_Decl.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Type_Definition,
              Sym.Enclosing_Region, Depth + 1);
      end;
   end Designates_Specific;

   function Is_Specific
     (Name : Optional_Tree; From : Region_Ptr;
      Is_Access : Boolean := False; Depth : Natural := 0) return Boolean;
   --  Return True if the object denoted by Name, or the one that it
   --  designates if Is_Access, is certain to be of a specific type

   function Is_Specific
     (Name : Optional_Tree; From : Region_Ptr;
      Is_Access : Boolean := False; Depth : Natural := 0) return Boolean
   is
      function Is_Right (Mark : Optional_Tree; From : Region_Ptr)
        return Boolean is
        (if Is_Access then Designates_Specific (Mark, From)
         else Is_Specific_Mark (Mark, From));

      Sym, Owner : Sym_Ptr;
   begin
      if Is_Null (Name) or else Depth > Max_Depth then
         return False;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      begin
         if T in Identifier.Tree then
            Sym := Lookup_In_Region_Chain (From, Identifier.Tree (T).Str);
         elsif T in Selection.Tree then
            Owner := Strict_Ada.Extended_Type
              (Selection.Tree (T).Prefix, From);
            if Owner /= null and then Strict_Ada.Designated_Type (Owner) /= null
            then
               Owner := Strict_Ada.Designated_Type (Owner);
            end if;
            if Owner = null then
               Sym := Strict_Ada.Name_Symbol (Name, From);
            else
               Sym := Strict_Ada.Component (Owner, Selection.Tree (T).Selector);
               if Sym = null then
                  --  Object.Function
                  Sym := Strict_Ada.Operation_Of
                    (Owner, Subtree_Image (Selection.Tree (T).Selector));
               end if;
            end if;
         elsif T in Invocation.Tree
           and then Not_Null (Invocation.Tree (T).Prefix)
         then
            declare
               Prefix : constant Optional_Tree := Invocation.Tree (T).Prefix;
            begin
               if Tree_Ptr_Of (Prefix).all in Identifier.Tree
                 and then Subtree_Image (Prefix) = """deref"""
               then
                  return not Is_Access
                    and then Is_Specific
                      (Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                       From, Is_Access => True, Depth => Depth + 1);
               elsif Not_Null (Strict_Ada.Class_Mark (Prefix)) then
                  return False;
               end if;
               Owner := Strict_Ada.Extended_Type (Prefix, From);
               if Tree_Ptr_Of (Prefix).all in
                 Identifier.Tree | Selection.Tree
               then
                  Sym := Strict_Ada.Name_Symbol (Prefix, From);
                  if Sym /= null and then Sym.Kind = Type_Sym_Kind then
                     --  A conversion or a qualified expression
                     return Is_Right (Prefix, From);
                  elsif Tree_Ptr_Of (Prefix).all in Selection.Tree
                    or else
                      (Sym /= null and then Sym.Kind = Operation_Sym_Kind)
                  then
                     if Is_Specific (Prefix, From, Is_Access, Depth + 1)
                       and then
                         (Sym = null or else Sym.Kind = Operation_Sym_Kind)
                       and then
                         (Owner = null or else not Strict_Ada.Is_Array (Owner))
                     then
                        --  A call
                        return True;
                     end if;
                  end if;
               end if;
               if Owner = null then
                  return False;
               elsif Strict_Ada.Is_Array (Owner) then
                  Sym := Strict_Ada.Find (Owner, "Comp");
               else
                  --  An element of a container
                  Sym := Strict_Ada.Inherited (Owner, "Iterator_Element");
               end if;
               return Sym /= null and then not Is_Access
                 and then not Strict_Ada.Is_Class_Wide_Subtype (Sym);
            end;
         end if;
      end;

      if Sym = null or else Is_Null (Sym.Definition) then
         return False;
      end if;
      declare
         Def : Trees.Tree'Class renames Tree_Ptr_Of (Sym.Definition).all;
      begin
         if Def in Operation.Tree then
            return Is_Right (Result_Mark (Sym), Sym.Enclosing_Region);
         elsif Def in Param_Decl.Tree then
            return Is_Right
              (Param_Decl.Tree (Def).Param_Type, Sym.Enclosing_Region);
         elsif Def not in Obj_Decl.Tree then
            return False;
         elsif Not_Null (Obj_Decl.Tree (Def).Obj_Type) then
            return Is_Right
              (Obj_Decl.Tree (Def).Obj_Type, Sym.Enclosing_Region);
         else
            --  A renaming
            return Is_Specific
              (Obj_Decl.Tree (Def).Obj_Value, Sym.Enclosing_Region,
               Is_Access, Depth + 1);
         end if;
      end;
   end Is_Specific;

   function View_For (Name : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
      View : constant Sym_Ptr :=
        View_Type (Strict_Ada.Extended_Type (Name, From));
   begin
      return
        (if View /= null and then Is_Specific (Name, From) then View
         else null);
   end View_For;

   --------------------------- Legality rules ---------------------------

   function Is_Indexable (Sym : Sym_Ptr) return Boolean is
     (Strict_Ada.Aspect_Name (Sym, "Constant_Indexing") /= ""
      or else Strict_Ada.Aspect_Name (Sym, "Variable_Indexing") /= "");

   function Unit_Region (Sym : Sym_Ptr) return Region_Ptr is
   --  Return the outermost region around Sym that is not the library.
   --  TBD: A child unit is part of the unit of its parent here.
      Region : Region_Ptr := Sym.Enclosing_Region;
   begin
      while Region.Enclosing_Region /= null
        and then Region.Enclosing_Region /= Library_Region
      loop
         Region := Region.Enclosing_Region;
      end loop;
      return Region;
   end Unit_Region;

   function Discriminants (Sym : Sym_Ptr) return Lists.List is
   --  Return the discriminants as parameters of T@Constrain
      Func : constant Sym_Ptr := Strict_Ada.Find (Sym, "Constrain");
   begin
      return
        (if Func = null or else Is_Null (Func.Definition)
           or else Tree_Ptr_Of (Func.Definition).all not in Operation.Tree
         then Lists.Empty_List
         else Operation.Tree
           (Tree_Ptr_Of (Func.Definition).all).Operation_Inputs);
   end Discriminants;

   function Problem (Sym : Sym_Ptr) return String is
      Name : constant String := Strict_Ada.Aspect_Name (Sym, Aspect);
      View : Sym_Ptr;
      Discrs : Lists.List;
      Mark : Optional_Tree;
   begin
      if not Is_Indexable (Sym) then
         return Aspect & " needs an indexable container type, but "
           & Sym_Name (Sym) & " has neither Constant_Indexing nor "
           & "Variable_Indexing";
      end if;
      View := Named_Type (Sym);
      if View = null then
         return Aspect & " must name a type, but " & Name & " is not one";
      elsif Unit_Region (View).Syms /= Unit_Region (Sym).Syms then
         return Name & " must be declared in the same compilation unit as "
           & Sym_Name (Sym) & " for " & Aspect;
      elsif not Is_Indexable (View)
        or else Strict_Ada.Aspect_Name (View, "Default_Iterator") = ""
        or else Strict_Ada.Inherited (View, "Iterator_Element") = null
      then
         return Name & " must be an iterable container type for " & Aspect
           & "; it needs an indexing aspect, Default_Iterator and "
           & "Iterator_Element";
      end if;
      Discrs := Discriminants (View);
      if Lists.Is_Empty (Discrs) and then Strict_Ada.Has_Discriminants (View)
      then
         --  They are inherited
         return "";
      elsif Lists.Length (Discrs) /= 1 then
         return Name & " must have exactly one discriminant for " & Aspect;
      end if;
      Mark := Designated_Mark
        (Param_Decl.Tree
           (Tree_Ptr_Of (Lists.Nth_Element (Discrs, 1)).all).Param_Type);
      if Is_Null (Mark) then
         return "The discriminant of " & Name
           & " must be an access discriminant for " & Aspect;
      elsif not Is_Specific_Mark (Mark, View.Enclosing_Region)
        or else Strict_Ada.Declared_Type
          (Strict_Ada.Type_Symbol (Mark, View.Enclosing_Region)) /=
            Strict_Ada.Declared_Type (Sym)
      then
         return "The discriminant of " & Name & " must designate "
           & Sym_Name (Sym) & " for " & Aspect;
      end if;
      return "";
   end Problem;

end PSC.Trees.Semantics.Iterator_Views;
