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

with Ada.Strings.Fixed;

with PSC.Ada_Issues;
with PSC.Strings;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Iterator;
with PSC.Trees.Lists;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Selection;
with PSC.Trees.Semantics.Actual_Types;
with PSC.Trees.Semantics.Info; use PSC.Trees.Semantics.Info;
with PSC.Trees.Semantics.Strict_Ada;
with PSC.Trees.Type_Decl;
package body PSC.Trees.Semantics.Unconstrained is
   use Symbols;

   Max_Depth : constant := 50;
   --  Limit for chains of declarations, in case of an illegal program

   function Is_Unconstrained_Array (Sym : Sym_Ptr) return Boolean is
     (Strict_Ada.Is_Array (Sym)
      and then Strict_Ada.Find (Sym, "First_1") = null
      and then Strict_Ada.Find (Sym, "Constraint") = null);
   --  T@Constraint is for an index constraint with the name of a subtype

   function Is_Definite_Subtype
     (Sym : Sym_Ptr; Place : Region_Ptr; Depth : Natural := 0)
      return Boolean is
   --  Do the work of Is_Definite for the subtype Sym, seen from Place
      Comp : Sym_Ptr;
   begin
      if Sym = null or else Depth > Max_Depth then
         return True;
      elsif Strict_Ada.Is_Class_Wide_Subtype (Sym)
        or else Actual_Types.Has_Unknown_Discriminants (Sym, Place)
      then
         return False;
      elsif not Strict_Ada.Is_Array (Sym) then
         return Strict_Ada.Is_Constrained (Sym)
           or else Strict_Ada.Has_Default_Discriminants (Sym);
      elsif Is_Unconstrained_Array (Sym) then
         return False;
      end if;
      Comp := Strict_Ada.Find (Sym, "Comp");
      return Is_Unconstrained_Array (Comp)
        or else Is_Definite_Subtype (Comp, Place, Depth + 1);
   end Is_Definite_Subtype;

   function Is_Class_Wide (Mark : Optional_Tree) return Boolean is
     (Strict_Ada.Is_Class_Wide (Mark)
      or else Qualifier.Qualifiers (Mark) (Qualifier.Is_Polymorphic));

   function Is_Definite (Mark : Optional_Tree; From : Region_Ptr)
     return Boolean is
     (Is_Null (Mark)
      or else
        (not Is_Class_Wide (Mark)
         and then Is_Definite_Subtype
           (Strict_Ada.Type_Symbol (Mark, From), From)));

   function Has_Initial_Value
     (Mark : Optional_Tree; From : Region_Ptr; Is_Limited : Boolean := False)
      return Boolean is
     (Is_Definite (Mark, From)
      or else
        (not Is_Limited
         and then Is_Unconstrained_Array
           (Strict_Ada.Type_Symbol (Mark, From))));

   function Is_Hidden (Name : String) return Boolean is
     (Ada.Strings.Fixed.Index (Name, "@") > 0);

   function Is_In_Instance (From : Region_Ptr) return Boolean is
   --  Return True if From is the region of an instance, or within one.  The
   --  generic unit itself has been checked, and the actual types are checked
   --  elsewhere.
     (From /= null
      and then (Actual_Types.Place_Of (From) /= From
                or else Is_In_Instance (From.Enclosing_Region)));

   procedure Check_Variable
     (T : in out Obj_Decl.Tree; From : Region_Ptr; Is_Limited : Boolean) is
   begin
      if Is_Hidden (Strings.To_String (T.Name.Str))
        or else T.Is_Generic_Formal
        or else Is_Definite (T.Obj_Type, From)
      then
         return;
      elsif Has_Initial_Value (T.Obj_Type, From, Is_Limited) then
         T.Starts_Empty := True;
         Ada_Issues.Log_Use (AI_Name, Find_Source_Pos (T.Obj_Type));
      elsif not Is_In_Instance (From) then
         Sem_Error
           ("an object of an indefinite subtype needs "
            & (if Strict_Ada.Has_Discriminants
                    (Strict_Ada.Type_Symbol (T.Obj_Type, From))
                 and then not Is_Class_Wide (T.Obj_Type)
               then "a constraint or " else "")
            & "an initial value", Find_Source_Pos (T.Obj_Type));
      end if;
   end Check_Variable;

   procedure Check_Component
     (T : Obj_Decl.Tree; From : Region_Ptr; Is_Limited : Boolean) is
   begin
      if Is_Hidden (Strings.To_String (T.Name.Str))
        or else Not_Null (T.Constraint)
        or else T.Is_Generic_Formal
        or else Is_Definite (T.Obj_Type, From)
      then
         return;
      elsif Not_Null (T.Obj_Value)
        or else Has_Initial_Value (T.Obj_Type, From, Is_Limited)
      then
         Ada_Issues.Log_Use (AI_Name, Find_Source_Pos (T.Obj_Type));
      elsif not Is_In_Instance (From) then
         Sem_Error
           ("a component of an indefinite subtype needs a default expression",
            Find_Source_Pos (T.Obj_Type));
      end if;
   end Check_Component;

   procedure Check_Array_Type (Sym : Sym_Ptr; From : Region_Ptr) is
      Comp : constant Sym_Ptr := Strict_Ada.Hidden (Sym, "Comp");
   begin
      if Comp /= null and then Not_Null (Comp.Definition)
        and then Tree_Ptr_Of (Comp.Definition).all in Type_Decl.Tree
        and then Strict_Ada.Hidden (Comp, "First_1") = null
        and then Strict_Ada.Find (Comp, "Constraint") = null
        and then not Is_Definite
          (Type_Decl.Tree (Tree_Ptr_Of (Comp.Definition).all)
             .Type_Definition, From)
      then
         Ada_Issues.Log_Use
           (AI_Name, Find_Source_Pos
              (Type_Decl.Tree (Tree_Ptr_Of (Comp.Definition).all)
                 .Type_Definition));
      end if;
   end Check_Array_Type;

   procedure Check_Allocator
     (Mark : Optional_Tree; From : Region_Ptr; Is_Legal : out Boolean) is
   begin
      Is_Legal := Is_Definite (Mark, From) or else Is_In_Instance (From);
      if not Is_Legal then
         Sem_Error
           ("an allocator for an indefinite subtype needs "
            & (if Is_Class_Wide (Mark) then ""
               else "a constraint or ")
            & "an initial value", Find_Source_Pos (Mark));
      end if;
   end Check_Allocator;

   function Is_Component (Sym : Sym_Ptr) return Boolean is
     (Sym.Sem_Info /= null
      and then Sym.Sem_Info.all in Object_Semantic_Info'Class
      and then Object_Sem_Ptr (Sym.Sem_Info).Originating_Module /= null);

   function Aspect_Of
     (Name : Optional_Tree; From : Region_Ptr; Depth : Natural)
      return Aspect_Value
   is
      function Of_Subtype (Sym : Sym_Ptr) return Aspect_Value is
      --  Return the aspect for a component of subtype Sym
        (if Is_Unconstrained_Array (Sym)
           or else
             (Strict_Ada.Has_Discriminants (Sym)
              and then not Strict_Ada.Is_Constrained (Sym))
         then Is_False else Is_True);

      function Of_Iterator (Iter : Iterator.Tree; From : Region_Ptr)
        return Aspect_Value is
      --  Return the aspect of X in "for X of A"
         Its_Type : constant Sym_Ptr :=
           (if Iterator."=" (Iter.Kind, Iterator.Each_Value)
            then Strict_Ada.Extended_Type (Iter.Obj_Value, From) else null);
      begin
         return
           (if Its_Type /= null and then Strict_Ada.Is_Array (Its_Type)
              and then Strict_Ada.Find (Its_Type, "Row") = null
            then Of_Subtype (Strict_Ada.Find (Its_Type, "Comp"))
            else Is_True);
      end Of_Iterator;

      function Of_Declaration (Obj : Sym_Ptr) return Aspect_Value is
      begin
         if Obj /= null and then Not_Null (Obj.Definition)
           and then Tree_Ptr_Of (Obj.Definition).all in Iterator.Tree
         then
            return Of_Iterator
              (Iterator.Tree (Tree_Ptr_Of (Obj.Definition).all),
               Obj.Enclosing_Region);
         elsif Obj = null or else Is_Null (Obj.Definition)
           or else Tree_Ptr_Of (Obj.Definition).all not in Obj_Decl.Tree
         then
            return Is_True;
         end if;
         declare
            Decl : Obj_Decl.Tree renames
              Obj_Decl.Tree (Tree_Ptr_Of (Obj.Definition).all);
            Its_Subtype : constant Sym_Ptr :=
              (if Is_Null (Decl.Obj_Type) then null
               else Strict_Ada.Type_Symbol
                 (Decl.Obj_Type, Obj.Enclosing_Region));
         begin
            if Decl.Is_Ref then
               return
                 (if Is_Null (Decl.Obj_Value) then Is_True
                  else Aspect_Of
                    (Decl.Obj_Value, Obj.Enclosing_Region, Depth + 1));
            elsif Decl.Is_Generic_Formal and then Is_Unconstrained_Array
              (Its_Subtype)
            then
               --  The actual might be constrained
               return Is_True;
            elsif Is_Component (Obj) then
               return
                 (if Not_Null (Decl.Constraint) then Is_True
                  else Of_Subtype (Its_Subtype));
            elsif Decl.Starts_Empty then
               return Is_False;
            else
               return
                 (if Its_Subtype /= null
                    and then Strict_Ada.Has_Discriminants (Its_Subtype)
                    and then not Strict_Ada.Is_Constrained (Its_Subtype)
                    and then Strict_Ada.Has_Default_Discriminants
                      (Its_Subtype)
                  then Is_False else Is_True);
            end if;
         end;
      end Of_Declaration;

      function Selected (Prefix, Selector : Optional_Tree)
        return Aspect_Value is
         Prefix_Type : Sym_Ptr := Strict_Ada.Subtype_Of (Prefix, From);
      begin
         if Prefix_Type = null then
            if Strict_Ada.Name_Symbol (Name, From) /= null then
               --  An object in a package
               return Of_Declaration (Strict_Ada.Name_Symbol (Name, From));
            end if;
            Prefix_Type := Strict_Ada.Extended_Type (Prefix, From);
         end if;
         if Prefix_Type /= null
           and then Strict_Ada.Designated_Type (Prefix_Type) /= null
         then
            Prefix_Type := Strict_Ada.Designated_Type (Prefix_Type);
         end if;
         return
           (if Prefix_Type = null then Is_True
            else Of_Declaration
              (Strict_Ada.Component (Prefix_Type, Selector)));
      end Selected;
   begin
      if Is_Null (Name) or else Depth > Max_Depth then
         return Is_True;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
         Sym : Sym_Ptr;
      begin
         if T in Identifier.Tree then
            return Of_Declaration (Strict_Ada.Name_Symbol (Name, From));
         elsif T in Selection.Tree then
            return Selected
              (Selection.Tree (T).Prefix, Selection.Tree (T).Selector);
         elsif T in Qualified_Name.Tree then
            return Selected
              (Qualified_Name.Tree (T).Prefix, Qualified_Name.Tree (T).Id);
         elsif T in Invocation.Tree
           and then Not_Null (Invocation.Tree (T).Prefix)
         then
            if Strict_Ada.Type_Symbol (Invocation.Tree (T).Prefix, From)
              /= null
            then
               --  A view conversion
               return
                 (if Lists.Length (Invocation.Tree (T).Operands) /= 1
                  then Is_True
                  else Aspect_Of
                    (Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                     From, Depth + 1));
            end if;
            Sym := Strict_Ada.Extended_Type
              (Invocation.Tree (T).Prefix, From);
            if Sym /= null and then Strict_Ada.Designated_Type (Sym) /= null
            then
               Sym := Strict_Ada.Designated_Type (Sym);
            end if;
            return
              (if Sym /= null and then Strict_Ada.Is_Array (Sym)
                 and then not Strict_Ada.Is_Interval
                   (Lists.Nth_Element (Invocation.Tree (T).Operands, 1))
               then Of_Subtype (Strict_Ada.Find
                 (Strict_Ada.Row_Type (Sym, Max_Depth), "Comp"))
               else Is_True);
         end if;
         return Is_True;
      end;
   end Aspect_Of;

   function Constrained_Aspect
     (Name : Optional_Tree; From : Region_Ptr) return Aspect_Value is
     (Aspect_Of (Name, From, 0));

end PSC.Trees.Semantics.Unconstrained;
