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
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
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

   function Declaration_Of (Op : Operation_Sem_Ptr) return Optional_Tree is
   --  Return the declaration that determines the hidden parameters of Op.
   --  This is not that of a body, since the types might look different from
   --  there, where a full view is visible.  For a renaming, or an operation
   --  that a derived type inherits, it is that of the original operation,
   --  which is the one that is called.
      Result : Operation_Sem_Ptr := Op;
   begin
      for I in 1 .. Max_Depth loop
         if Result.Equiv_To /= null and then Result.Equiv_To /= Result then
            Result := Result.Equiv_To;
         elsif Result.Spec_Sem /= null and then Result.Spec_Sem /= Result then
            Result := Result.Spec_Sem;
         elsif Result.Originating_Operation /= null
           and then Result.Originating_Operation /= Result
         then
            Result := Result.Originating_Operation;
         else
            exit;
         end if;
      end loop;
      return Result.Definition;
   end Declaration_Of;

   function Name_Of (Input : Optional_Tree) return String is
   --  Return the name of a formal parameter, or "" if there is none
     (if Tree_Ptr_Of (Input).all in Param_Decl.Tree
        and then Not_Null (Param_Decl.Tree (Tree_Ptr_Of (Input).all).Name)
      then Subtree_Image (Param_Decl.Tree (Tree_Ptr_Of (Input).all).Name)
      else "");

   function Position_Of_Input
     (Op : Operation.Tree; Name : String) return Natural is
   --  Return the number of the formal parameter with the given name, or 0
   begin
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         if Name_Of (Lists.Nth_Element (Op.Operation_Inputs, I)) = Name then
            return I;
         end if;
      end loop;
      return 0;
   end Position_Of_Input;

   function Count_Position (Op : Operation.Tree) return Natural is
   --  Return the number of the parameter Count@ of a built-in operation that
   --  passes its other parameters on to another subprogram, or 0
     (if Op.Is_Import then Position_Of_Input (Op, "Count@") else 0);

   function Is_Hidden_Input
     (Op : Operation.Tree; Input : Optional_Tree) return Boolean is
   --  Return True if there is a hidden parameter for the formal parameter
   --  Input of Op
   begin
      if Tree_Ptr_Of (Input).all not in Param_Decl.Tree
        or else Name_Of (Input) = "Self@"
        or else (Op.Is_Import and then Count_Position (Op) = 0)
      then
         return False;
      end if;
      declare
         use all type Param_Decl.Param_Kind;
         Param : Param_Decl.Tree renames
           Param_Decl.Tree (Tree_Ptr_Of (Input).all);
         Region : Region_Ptr;
         Its_Subtype : Sym_Ptr;
      begin
         if Param.Kind not in Var_Param | Ref_Var_Param | Out_Param
           or else Param.Sem_Info = null
           or else Param.Sem_Info.all not in Param_Semantic_Info'Class
           or else Param_Sem_Ptr (Param.Sem_Info).Associated_Symbol = null
         then
            return False;
         end if;
         Region := Param_Sem_Ptr
           (Param.Sem_Info).Associated_Symbol.Enclosing_Region;
         if not Is_Strict_Ada_Region (Region)
           or else Region.Associated_Symbol = null
           or else Region.Associated_Symbol.Kind /= Operation_Sym_Kind
         then
            return False;
         elsif Is_Class_Wide (Param.Param_Type) then
            return True;
         end if;
         Its_Subtype := Strict_Ada.Type_Symbol (Param.Param_Type, Region);
         return Its_Subtype /= null
           and then
             (Is_Unconstrained_Array (Its_Subtype)
              or else Strict_Ada.Is_Class_Wide_Subtype (Its_Subtype)
              or else
                (Strict_Ada.Has_Discriminants (Its_Subtype)
                 and then not Strict_Ada.Is_Constrained (Its_Subtype)));
      end;
   end Is_Hidden_Input;

   function Has_Hidden_Parameter
     (Op : Operation_Sem_Ptr; Input : Positive) return Boolean is
      Decl : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Declaration_Of (Op)).all);
   begin
      return Input <= Lists.Length (Decl.Operation_Inputs)
        and then Is_Hidden_Input
          (Decl, Lists.Nth_Element (Decl.Operation_Inputs, Input));
   end Has_Hidden_Parameter;

   function Num_Hidden_Parameters
     (Op : Operation_Sem_Ptr; Before : Positive := Positive'Last)
      return Natural
   is
      Result : Natural := 0;
   begin
      if Op = null or else Is_Null (Declaration_Of (Op))
        or else Tree_Ptr_Of (Declaration_Of (Op)).all not in Operation.Tree
      then
         return 0;
      end if;
      for I in 1 .. Natural'Min
        (Before - 1,
         Lists.Length (Operation.Tree
           (Tree_Ptr_Of (Declaration_Of (Op)).all).Operation_Inputs))
      loop
         if Has_Hidden_Parameter (Op, I) then
            Result := Result + 1;
         end if;
      end loop;
      return Result;
   end Num_Hidden_Parameters;

   function Is_Forwarded_Count
     (Op : Operation_Sem_Ptr; Input : Positive) return Boolean is
     (Not_Null (Op.Definition)
      and then Tree_Ptr_Of (Op.Definition).all in Operation.Tree
      and then Count_Position
        (Operation.Tree (Tree_Ptr_Of (Op.Definition).all)) = Input);

   function Forwarded_Count (Op : Operation_Sem_Ptr) return Natural is
      Decl : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Op.Definition).all);
   begin
      return Lists.Length (Decl.Operation_Inputs)
        - Position_Of_Input (Decl, "Self@") + 1
        + Num_Hidden_Parameters (Op);
   end Forwarded_Count;

   function Operation_Of (Formal : Sym_Ptr) return Operation_Sem_Ptr is
     (Operation_Sem_Ptr
        (Formal.Enclosing_Region.Associated_Symbol.Sem_Info));

   function Input_Number (Formal : Sym_Ptr) return Positive is
     (Positive (Formal.Index) - Lists.Length (Operation.Tree
        (Tree_Ptr_Of (Operation_Of (Formal).Definition).all)
          .Operation_Outputs));

   function Is_Hidden_Formal (Sym : Sym_Ptr) return Boolean is
   --  Return True for a formal parameter that has a hidden one
     (Not_Null (Sym.Definition)
      and then Tree_Ptr_Of (Sym.Definition).all in Param_Decl.Tree
      and then Sym.Enclosing_Region /= null
      and then Sym.Enclosing_Region.Associated_Symbol /= null
      and then Sym.Enclosing_Region.Associated_Symbol.Kind =
        Operation_Sym_Kind
      and then Sym.Enclosing_Region.Associated_Symbol.Sem_Info /= null
      and then Sym.Enclosing_Region.Associated_Symbol.Sem_Info.all
        in Operation_Semantic_Info'Class
      and then Natural (Sym.Index) > Lists.Length (Operation.Tree
        (Tree_Ptr_Of (Operation_Of (Sym).Definition).all)
          .Operation_Outputs)
      and then Has_Hidden_Parameter (Operation_Of (Sym), Input_Number (Sym)));

   function Hidden_Position (Formal : Sym_Ptr) return Positive is
      Op : Operation.Tree renames Operation.Tree
        (Tree_Ptr_Of (Operation_Of (Formal).Definition).all);
   begin
      return Lists.Length (Op.Operation_Outputs)
        + Lists.Length (Op.Operation_Inputs)
        + Num_Hidden_Parameters
            (Operation_Of (Formal), Before => Input_Number (Formal)) + 1;
   end Hidden_Position;

   function Can_Change (Sym : Sym_Ptr) return Boolean is
   --  Return True if an assignment can change the discriminants of a variable
   --  of subtype Sym.  A tagged object is always constrained, RM 3.7.2 (3/3);
   --  only a limited tagged type can have defaults for its discriminants.
     (Sym /= null and then Strict_Ada.Has_Discriminants (Sym)
      and then not Strict_Ada.Is_Constrained (Sym)
      and then Strict_Ada.Has_Default_Discriminants (Sym)
      and then not Strict_Ada.Is_Tagged (Sym));

   function Needs_Mark (Its_Type : Type_Sem_Ptr) return Boolean is
     (Its_Type /= null and then Its_Type.Associated_Symbol /= null
      and then Its_Type.Associated_Symbol.Enclosing_Region /= null
      and then Is_Strict_Ada_Region
        (Its_Type.Associated_Symbol.Enclosing_Region)
      and then Strict_Ada.Has_Default_Discriminants
        (Its_Type.Associated_Symbol)
      and then not Strict_Ada.Is_Tagged (Its_Type.Associated_Symbol));

   function Has_Constrained_Partial_View (Sym : Sym_Ptr) return Boolean is
   --  Return True if the type Sym or an ancestor of it has one, RM 3.10.2
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Depth loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Actual_Types.Hides_Discriminants
           (Next, Next.Enclosing_Region.Enclosing_Region)
         then
            return True;
         end if;
         Next := Strict_Ada.Parent (Next);
      end loop;
      return False;
   end Has_Constrained_Partial_View;

   function Access_Definition (Sym : Sym_Ptr) return Optional_Tree is
   --  Return the definition of the access type Sym, or a null tree
      Next : Sym_Ptr := Sym;
      Def : Optional_Tree;
   begin
      for I in 1 .. Max_Depth loop
         exit when Next = null or else Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Type_Decl.Tree;
         Def := Type_Decl.Tree
           (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
         if Not_Null (Def) then
            Def := Qualifier.Unqualified_Tree (Def);
            if Tree_Ptr_Of (Def).all in Qualified_Name.Tree
              and then Tree_Ptr_Of (Qualified_Name.Tree
                (Tree_Ptr_Of (Def).all).Prefix).all in Invocation.Tree
            then
               return Def;
            end if;
         end if;
         Next := Strict_Ada.Parent (Next);
      end loop;
      return Null_Optional_Tree;
   end Access_Definition;

   function Is_Pool_Specific (Sym : Sym_Ptr) return Boolean is
   --  Return True for an access type without "all" or "constant"
     (Not_Null (Access_Definition (Sym))
      and then not Qualified_Name.Tree
        (Tree_Ptr_Of (Access_Definition (Sym)).all).Is_Aliased);

   Always : constant Object_Aspect := (Is_True, null);
   Never  : constant Object_Aspect := (Is_False, null);

   function Is_Dereference (Name : Optional_Tree) return Boolean is
   --  Return True if Name is P.all, which the parser represents as "deref" (P)
     (Not_Null (Name) and then Tree_Ptr_Of (Name).all in Invocation.Tree
      and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix)
      and then Subtree_Image
        (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix) = """deref""");

   function Changeable_Type
     (Name : Optional_Tree; From : Region_Ptr) return Sym_Ptr is
   --  Return the designated type if Name is a dereference and this type has
   --  discriminants with defaults and is not constrained, or else null.  Also
   --  return null if the access type is an access-to-constant type.
      Operand : constant Optional_Tree := Lists.Nth_Element
        (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands, 1);
      Access_Type : constant Sym_Ptr := Strict_Ada.Extended_Type
        (Operand, From);
      Designated : constant Sym_Ptr :=
        (if Access_Type = null then Strict_Ada.Extended_Type (Name, From)
         else Strict_Ada.Designated_Type (Access_Type));
         --  The type of Operand is null if it is anonymous
   begin
      return
        (if not Can_Change (Designated)
           or else Strict_Ada.Designates_Constant (Operand, From)
         then null
         else Designated);
   end Changeable_Type;

   function Of_Dereference
     (Name : Optional_Tree; From : Region_Ptr) return Object_Aspect is
   --  Return the aspect of the dereference Name
      Designated : constant Sym_Ptr := Changeable_Type (Name, From);
   begin
      return
        (if Designated = null then Always
         elsif Has_Constrained_Partial_View (Designated) then Never
         elsif Is_Pool_Specific (Strict_Ada.Extended_Type
           (Lists.Nth_Element
              (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands, 1), From))
         then Always
         else (Of_Object, null));
   end Of_Dereference;

   function Is_Allocated
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
     (Is_Dereference (Name)
      and then Changeable_Type (Name, From) /= null
      and then Of_Dereference (Name, From) = Always);

   function Aspect_Of
     (Name : Optional_Tree; From : Region_Ptr; Depth : Natural)
      return Object_Aspect
   is
      function Of_Subtype (Sym : Sym_Ptr) return Object_Aspect is
      --  Return the aspect for a component of subtype Sym
        (if Is_Unconstrained_Array (Sym) or else Can_Change (Sym)
         then Never else Always);

      function Of_Iterator (Iter : Iterator.Tree; From : Region_Ptr)
        return Object_Aspect is
      --  Return the aspect of X in "for X of A"
         Its_Type : constant Sym_Ptr :=
           (if Iterator."=" (Iter.Kind, Iterator.Each_Value)
            then Strict_Ada.Extended_Type (Iter.Obj_Value, From) else null);
      begin
         return
           (if Its_Type /= null and then Strict_Ada.Is_Array (Its_Type)
              and then Strict_Ada.Find (Its_Type, "Row") = null
            then Of_Subtype (Strict_Ada.Find (Its_Type, "Comp"))
            else Always);
      end Of_Iterator;

      function Is_Copy (Obj : Sym_Ptr) return Boolean is
      --  Return True for X@Copy, see Copies_For_Conversions in
      --  PSC.Trees.Semantics.Static
        (Ada.Strings.Fixed.Index (Sym_Name (Obj), "X@Copy") = 1);

      function Of_Declaration (Obj : Sym_Ptr) return Object_Aspect is
      begin
         if Obj /= null and then Not_Null (Obj.Definition)
           and then Tree_Ptr_Of (Obj.Definition).all in Iterator.Tree
         then
            return Of_Iterator
              (Iterator.Tree (Tree_Ptr_Of (Obj.Definition).all),
               Obj.Enclosing_Region);
         elsif Obj /= null and then Is_Hidden_Formal (Obj) then
            return (Of_Formal, Obj);
         elsif Obj = null or else Is_Null (Obj.Definition)
           or else Tree_Ptr_Of (Obj.Definition).all not in Obj_Decl.Tree
         then
            return Always;
         end if;
         declare
            Decl : Obj_Decl.Tree renames
              Obj_Decl.Tree (Tree_Ptr_Of (Obj.Definition).all);
            Its_Subtype : constant Sym_Ptr :=
              (if Is_Null (Decl.Obj_Type) then null
               else Strict_Ada.Type_Symbol
                 (Decl.Obj_Type, Obj.Enclosing_Region));
         begin
            if Is_Copy (Obj) and then Not_Null (Decl.Obj_Value)
              and then Tree_Ptr_Of (Decl.Obj_Value).all in Invocation.Tree
            then
               --  The copy of a view conversion, which is assigned back
               return Aspect_Of
                 (Decl.Obj_Value, Obj.Enclosing_Region, Depth + 1);
            elsif Decl.Is_Ref then
               return
                 (if Is_Null (Decl.Obj_Value) then Always
                  else Aspect_Of
                    (Decl.Obj_Value, Obj.Enclosing_Region, Depth + 1));
            elsif Decl.Is_Generic_Formal and then Is_Unconstrained_Array
              (Its_Subtype)
            then
               --  The actual might be constrained
               return Always;
            elsif Is_Component (Obj) then
               return
                 (if Not_Null (Decl.Constraint) then Always
                  else Of_Subtype (Its_Subtype));
            elsif Decl.Starts_Empty then
               return Never;
            else
               return
                 (if Can_Change (Its_Subtype) then Never else Always);
            end if;
         end;
      end Of_Declaration;

      function Of_Element
        (Prefix : Optional_Tree; Is_Resolved : Boolean := False)
         return Object_Aspect
      is
      --  Return the aspect of a component of the array Prefix, which can be a
      --  row of an array of more dimensions if Is_Resolved
         Has_Type : constant Boolean := Is_Resolved
           and then Sem_Info (Resolved_Tree (Prefix)) /= null
           and then Sem_Info (Resolved_Tree (Prefix)).all in
             Operand_Semantic_Info'Class
           and then Resolved_Type (Resolved_Tree (Prefix)) /= null;
         Sym : Sym_Ptr :=
           (if Has_Type
            then Resolved_Type (Resolved_Tree (Prefix)).Associated_Symbol
            else Strict_Ada.Extended_Type (Prefix, From));
      begin
         if Sym /= null and then Strict_Ada.Designated_Type (Sym) /= null then
            Sym := Strict_Ada.Designated_Type (Sym);
         end if;
         return
           (if Sym /= null and then Strict_Ada.Is_Array (Sym)
            then Of_Subtype (Strict_Ada.Find
              (Strict_Ada.Row_Type (Sym, Max_Depth), "Comp"))
            else Always);
      end Of_Element;

      function Selected (Prefix, Selector : Optional_Tree)
        return Object_Aspect is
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
           (if Prefix_Type = null then Always
            else Of_Declaration
              (Strict_Ada.Component (Prefix_Type, Selector)));
      end Selected;
   begin
      if Is_Null (Name) or else Depth > Max_Depth then
         return Always;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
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
            if Subtree_Image (Invocation.Tree (T).Prefix) in
              """var_indexing""" | """indexing"""
            then
               --  The code generator sees this for A (I)
               return Of_Element
                 (Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                  Is_Resolved => True);
            end if;
            if Is_Dereference (Name) then
               return Of_Dereference (Name, From);
            end if;
            if Strict_Ada.Type_Symbol (Invocation.Tree (T).Prefix, From)
              /= null
            then
               --  A view conversion
               return
                 (if Lists.Length (Invocation.Tree (T).Operands) /= 1
                  then Always
                  else Aspect_Of
                    (Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                     From, Depth + 1));
            end if;
            return
              (if Strict_Ada.Is_Interval
                 (Lists.Nth_Element (Invocation.Tree (T).Operands, 1))
               then Always
               else Of_Element (Invocation.Tree (T).Prefix));
         end if;
         return Always;
      end;
   end Aspect_Of;

   function Constrained_Aspect
     (Name : Optional_Tree; From : Region_Ptr) return Object_Aspect is
     (Aspect_Of (Name, From, 0));

end PSC.Trees.Semantics.Unconstrained;
