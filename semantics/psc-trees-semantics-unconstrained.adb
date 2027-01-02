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
with PSC.Trees.Binary;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Iterator;
with PSC.Trees.Lists;
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
with PSC.Trees.Property;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Reference;
with PSC.Trees.Qualifier;
with PSC.Trees.Selection;
with PSC.Trees.Semantics.Actual_Types;
with PSC.Trees.Semantics.Info; use PSC.Trees.Semantics.Info;
with PSC.Trees.Semantics.Static;
with PSC.Trees.Semantics.Strict_Ada;
with PSC.Trees.Type_Decl;
with PSC.Trees.Unary;
package body PSC.Trees.Semantics.Unconstrained is
   use Symbols;

   Max_Depth : constant := 50;
   --  Limit for chains of declarations, in case of an illegal program

   function Is_Unconstrained_Array (Sym : Sym_Ptr) return Boolean is
     (Strict_Ada.Is_Array (Sym)
      and then Strict_Ada.Find (Sym, "First_1") = null
      and then Strict_Ada.Find (Sym, "Constraint") = null);
   --  T@Constraint is for an index constraint with the name of a subtype

   function Is_Exception_Occurrence (Sym : Sym_Ptr) return Boolean is
   --  Return True for Ada.Exceptions.Exception_Occurrence and Exception_Id.
   --  They are class-wide only in our implementation: for the user they are
   --  definite types.
      use type Type_Sem_Ptr, Module_Sem_Ptr;
   begin
      return Static.Exception_Type /= null
        and then Sym.Sem_Info /= null
        and then Sym.Sem_Info.all in Type_Semantic_Info'Class
        and then Type_Sem_Ptr (Sym.Sem_Info).Associated_Module =
          Static.Exception_Type.Associated_Module;
   end Is_Exception_Occurrence;

   function Is_Definite_Subtype
     (Sym : Sym_Ptr; Place : Region_Ptr; Depth : Natural := 0)
      return Boolean is
   --  Do the work of Is_Definite for the subtype Sym, seen from Place
      Comp : Sym_Ptr;
   begin
      if Sym = null or else Depth > Max_Depth
        or else Is_Exception_Occurrence (Sym)
      then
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

   type Specified is (Nothing, Yes, No);

   function Given_Value (Aspect : Optional_Tree; From : Region_Ptr)
     return Specified is
   --  Return the value that Aspect, which can be null, has in the region From
      Value, Known : Boolean;
   begin
      if Is_Null (Aspect) then
         return Nothing;
      end if;
      Strict_Ada.Get_Truth (Aspect, From, Value, Known);
      return (if not Known then Nothing elsif Value then Yes else No);
   end Given_Value;

   function Of_Type (Sym : Sym_Ptr) return Specified is
   --  Return the value specified for the subtype Sym, or the one that it
   --  inherits, unless it has a constraint
      Next   : Sym_Ptr := Sym;
      Aspect : Sym_Ptr;
   begin
      for I in 1 .. Max_Depth loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Aspect := Strict_Ada.Hidden (Next, "Is_Constrained");
         if Aspect /= null and then Not_Null (Aspect.Definition) then
            return Given_Value
              (Obj_Decl.Tree (Tree_Ptr_Of (Aspect.Definition).all)
                 .Constrained_Aspect, Next.Enclosing_Region);
         end if;
         exit when Strict_Ada.Hidden (Next, "First_1") /= null
           or else Strict_Ada.Hidden (Next, "Constraint") /= null;
         Next := Strict_Ada.Parent (Next);
      end loop;
      return Nothing;
   end Of_Type;

   function Has_Access_Discriminants (Sym : Sym_Ptr) return Boolean is
      List : constant Lists.List := Actual_Types.Discriminants_Of (Sym);
      Is_Access : Boolean := False;
   begin
      for I in 1 .. Lists.Length (List) loop
         if Tree_Ptr_Of (Lists.Nth_Element (List, I)).all in Param_Decl.Tree
         then
            Is_Access := Is_Access
              or else Strict_Ada.Designated_By
                (Param_Decl.Tree (Tree_Ptr_Of
                   (Lists.Nth_Element (List, I)).all).Param_Type,
                 Sym.Enclosing_Region) /= null;
         end if;
      end loop;
      return Is_Access;
   end Has_Access_Discriminants;

   function Is_Composite (Sym : Sym_Ptr) return Boolean is
     (Sym /= null
      and then
        (Strict_Ada.Is_Class_Wide_Subtype (Sym)
         or else Strict_Ada.Is_Array (Sym)
         or else Strict_Ada.Is_Record (Sym)
         or else Strict_Ada.Has_Discriminants (Sym)));

   function Is_Constrained_Subtype (Sym : Sym_Ptr; From : Region_Ptr)
     return Boolean is
   --  Return True if the composite subtype Sym is constrained
     (not Strict_Ada.Is_Class_Wide_Subtype (Sym)
      and then not Is_Unconstrained_Array (Sym)
      and then not Actual_Types.Has_Unknown_Discriminants (Sym, From)
      and then Strict_Ada.Is_Constrained (Sym));

   procedure Check_Access_Aspect
     (T : Obj_Decl.Tree; Sym : Sym_Ptr; From : Region_Ptr);

   function Owner (T : Obj_Decl.Tree; From : Region_Ptr) return Sym_Ptr is
      Name : constant String := Strings.To_String (T.Name.Str);
      At_Mark : constant Natural :=
        Ada.Strings.Fixed.Index (Name, "@Is_Constrained");
      Result : constant Sym_Ptr :=
        (if At_Mark = 0 then null
         else Lookup_In_Region
           (From, Strings.String_Lookup (Name (Name'First .. At_Mark - 1))));
   begin
      return
        (if Result /= null and then Result.Kind = Type_Sym_Kind
           and then Result.Sem_Info /= null
           and then Result.Sem_Info.all in Type_Semantic_Info'Class
         then Result else null);
   end Owner;

   procedure Check_Value
     (Aspect : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr;
      Is_Class, Is_Limited : Boolean) is
   --  Check the value Aspect that is given for a subtype Sym, or for an object
   --  of this subtype
      Pos : constant Source_Positions.Source_Position :=
        Find_Source_Pos (Aspect);
      Value, Known : Boolean;
   begin
      Strict_Ada.Get_Truth (Aspect, From, Value, Known);
      if not Known
        or else
          (Tree_Ptr_Of (Aspect).all in Identifier.Tree
           and then Subtree_Image (Aspect) (1) in '0' .. '9')
      then
         Sem_Error
           ("the aspect Constrained needs a static value of type Boolean",
            Pos);
      elsif Value or else Strict_Ada.Designated_Type (Sym) /= null then
         null;
      elsif not Is_Class and then Is_Constrained_Subtype (Sym, From) then
         Sem_Error
           ("the aspect Constrained cannot be False for a constrained subtype",
            Pos);
      elsif Is_Limited then
         Sem_Error
           ("the aspect Constrained cannot be False for a limited type", Pos);
      elsif not Is_Class and then Has_Access_Discriminants (Sym) then
         Sem_Error
           ("the aspect Constrained cannot be False for a type with access "
            & "discriminants", Pos);
      end if;
   end Check_Value;

   procedure Check_Parameter
     (T : Param_Decl.Tree; From : Region_Ptr; Is_Limited : Boolean)
   is
      Pos : constant Source_Positions.Source_Position :=
        Find_Source_Pos
          (if Is_Null (T.Constrained_Aspect) then T.Param_Type
           else T.Constrained_Aspect);
      Sym : Sym_Ptr;
      Is_Class : Boolean;
   begin
      if Is_Null (T.Constrained_Aspect) or else Is_In_Instance (From) then
         return;
      elsif not Param_Decl.Param_Is_Var (T.Kind) then
         Sem_Error
           ("the aspect Constrained cannot be specified for a parameter of "
            & "mode ""in""", Pos);
         return;
      end if;
      Sym := Strict_Ada.Type_Symbol (T.Param_Type, From);
      if Sym = null then
         return;
      end if;
      Is_Class := Is_Class_Wide (T.Param_Type)
        or else Strict_Ada.Is_Class_Wide_Subtype (Sym);
      if not Is_Class and then not Is_Composite (Sym) then
         Sem_Error
           ("the aspect Constrained can only be specified for a composite "
            & "subtype", Pos);
      else
         Check_Value
           (T.Constrained_Aspect, Sym, From, Is_Class, Is_Limited);
      end if;
   end Check_Parameter;

   procedure Check_Aspect
     (T : Obj_Decl.Tree; From : Region_Ptr; Is_Limited : Boolean)
   is
      Pos : constant Source_Positions.Source_Position :=
        (if Is_Null (T.Constrained_Aspect) then T.Name.Source_Pos
         else Find_Source_Pos (T.Constrained_Aspect));
      Sym : Sym_Ptr;
      Is_Class : Boolean := False;
   begin
      if Is_Null (T.Constrained_Aspect) or else Is_In_Instance (From) then
         return;
      elsif Is_Hidden (Strings.To_String (T.Name.Str)) then
         Sym := Owner (T, From);
      else
         Sym := Strict_Ada.Type_Symbol (T.Obj_Type, From);
         Is_Class := Is_Class_Wide (T.Obj_Type);
         if T.Is_Const then
            Sem_Error
              ("the aspect Constrained cannot be specified for a constant",
               Pos);
            return;
         end if;
      end if;
      if Sym = null then
         return;
      end if;
      Is_Class := Is_Class or else Strict_Ada.Is_Class_Wide_Subtype (Sym);
      if Strict_Ada.Designated_Type (Sym) /= null
        and then Owner (T, From) /= null
      then
         Check_Access_Aspect (T, Sym, From);
      elsif not Is_Class and then not Is_Composite (Sym) then
         Sem_Error
           ("the aspect Constrained can only be specified for a composite "
            & "subtype", Pos);
         return;
      end if;
      Check_Value (T.Constrained_Aspect, Sym, From, Is_Class, Is_Limited);
   end Check_Aspect;

   procedure Check_Variable
     (T : in out Obj_Decl.Tree; From : Region_Ptr; Is_Limited : Boolean) is
   begin
      if Is_Hidden (Strings.To_String (T.Name.Str))
        or else T.Is_Generic_Formal
        or else Is_Definite (T.Obj_Type, From)
      then
         return;
      elsif Has_Initial_Value (T.Obj_Type, From, Is_Limited)
        and then
          (if Given_Value (T.Constrained_Aspect, From) /= Nothing
           then Given_Value (T.Constrained_Aspect, From) = No
           else Of_Type (Strict_Ada.Type_Symbol (T.Obj_Type, From)) /= Yes)
      then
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

   function Of_Parameter
     (Param : Param_Decl.Tree; From : Region_Ptr) return Specified;

   function Is_Hidden_Input
     (Op : Operation.Tree; Input : Optional_Tree) return Boolean is
   --  Return True if there is a hidden parameter for the formal parameter
   --  Input of Op
   begin
      if Tree_Ptr_Of (Input).all not in Param_Decl.Tree
        or else Name_Of (Input) = "Self@"
        or else Is_Null
          (Param_Decl.Tree (Tree_Ptr_Of (Input).all).Param_Type)
          --  A lambda expression that has not been resolved yet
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
                 and then not Strict_Ada.Is_Constrained (Its_Subtype)
                 and then (not Strict_Ada.Is_Tagged (Its_Subtype)
                           or else Of_Parameter (Param, Region) /= Nothing)));
         --  A parameter of a specific tagged type counts as constrained, as
         --  in Ada 2022.  If it is a controlling one, then the operation can
         --  override one of a type without discriminants, and a call of that
         --  has no hidden parameter.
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

   function Of_Parameter
     (Param : Param_Decl.Tree; From : Region_Ptr) return Specified is
   --  Return the value that is specified for the formal parameter, or else
   --  for its nominal subtype
     (if Given_Value (Param.Constrained_Aspect, From) /= Nothing
      then Given_Value (Param.Constrained_Aspect, From)
      elsif Is_Class_Wide (Param.Param_Type) then Nothing
      else Of_Type (Strict_Ada.Type_Symbol (Param.Param_Type, From)));

   function Of_Formal_Object
     (T : Obj_Decl.Tree; From : Region_Ptr) return Specified is
   --  Likewise, for a generic formal object
     (if Given_Value (T.Constrained_Aspect, From) /= Nothing
      then Given_Value (T.Constrained_Aspect, From)
      elsif Is_Class_Wide (T.Obj_Type) then Nothing
      else Of_Type (Strict_Ada.Type_Symbol (T.Obj_Type, From)));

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
        (Tree_Ptr_Of (Access_Definition (Sym)).all).Is_Aliased
      and then Ada.Strings.Fixed.Index
        (Subtree_Image (Access_Definition (Sym)),
         "Access_Constant_Values") = 0);

   Always : constant Object_Aspect := (Is_True, null, Is_Pinned => False);
   Never  : constant Object_Aspect := (Is_False, null, Is_Pinned => False);
   Pinned : constant Object_Aspect := (Is_True, null, Is_Pinned => True);

   function Is_Definite_By_Constraint (Sym : Sym_Ptr) return Boolean is
   --  Return True for a constrained subtype of an array type, or of a type
   --  with discriminants
     (Sym /= null
      and then
        (if Strict_Ada.Is_Array (Sym) then not Is_Unconstrained_Array (Sym)
         else Strict_Ada.Has_Discriminants (Sym)
           and then Strict_Ada.Is_Constrained (Sym)));

   function Is_Dereference (Name : Optional_Tree) return Boolean is
   --  Return True if Name is P.all, which the parser represents as "deref" (P)
     (Not_Null (Name) and then Tree_Ptr_Of (Name).all in Invocation.Tree
      and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix)
      and then Subtree_Image
        (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix) = """deref""");

   function Designates_Class (Access_Type : Sym_Ptr) return Boolean is
   --  Return True if the designated subtype is class-wide
      Def : constant Optional_Tree := Access_Definition (Access_Type);
   begin
      return Not_Null (Def)
        and then Is_Class_Wide (Lists.Nth_Element
          (Invocation.Tree (Tree_Ptr_Of (Qualified_Name.Tree
             (Tree_Ptr_Of (Def).all).Prefix).all).Operands, 1));
   end Designates_Class;

   function Of_Designated
     (Access_Type, Designated : Sym_Ptr) return Specified is
   --  Return the value of the aspect that is specified for Access_Type, which
   --  is null if it is anonymous, or else for the designated subtype
     (if Of_Type (Access_Type) /= Nothing then Of_Type (Access_Type)
      else Of_Type (Designated));

   function Of_Dereference
     (Name : Optional_Tree; From : Region_Ptr) return Object_Aspect is
   --  Return the aspect of the dereference Name, RM 3.3 (23.6)
      Operand : constant Optional_Tree := Lists.Nth_Element
        (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands, 1);
      Access_Type : constant Sym_Ptr := Strict_Ada.Extended_Type
        (Operand, From);
      Designated : constant Sym_Ptr :=
        (if Access_Type = null then Strict_Ada.Extended_Type (Name, From)
         else Strict_Ada.Designated_Type (Access_Type));
         --  The type of Operand is null if it is anonymous
   begin
      if Designated = null
        or else Strict_Ada.Designates_Constant (Operand, From)
        or else Is_Definite_By_Constraint (Designated)
      then
         return Always;
      end if;
      case Of_Designated (Access_Type, Designated) is
         when Yes => return Pinned;
         when No  => return Never;
         when Nothing =>
            return
              (if not Can_Change (Designated) then Always
               elsif Has_Constrained_Partial_View (Designated) then Never
               elsif Is_Pool_Specific (Access_Type) then Pinned
               else (Of_Object, null, Is_Pinned => False));
      end case;
   end Of_Dereference;

   procedure Check_Access_Aspect
     (T : Obj_Decl.Tree; Sym : Sym_Ptr; From : Region_Ptr) is
   --  Check the aspect of the access type Sym
      Pos : constant Source_Positions.Source_Position :=
        Find_Source_Pos (T.Constrained_Aspect);
      Designated : constant Sym_Ptr := Strict_Ada.Designated_Type (Sym);
   begin
      if Strict_Ada.Parent (Sym) /= null then
         Sem_Error
           ("the aspect Constrained cannot be specified for a derived access "
            & "type or an access subtype", Pos);
      elsif Ada.Strings.Fixed.Index
        (Subtree_Image (Access_Definition (Sym)), "Access_Constant_Values") > 0
      then
         Sem_Error
           ("the aspect Constrained cannot be specified for an "
            & "access-to-constant type", Pos);
      elsif Designates_Class (Sym) then
         null;
      elsif not Is_Composite (Designated) then
         Sem_Error
           ("the aspect Constrained needs a composite designated subtype",
            Pos);
      elsif Given_Value (T.Constrained_Aspect, From) = No
        and then Is_Constrained_Subtype (Designated, From)
      then
         Sem_Error
           ("the aspect Constrained cannot be False if the designated subtype "
            & "is constrained", Pos);
      end if;
   end Check_Access_Aspect;

   procedure Check_Access
     (Expr : Optional_Tree; Target : Type_Sem_Ptr; From : Region_Ptr;
      Check : out Optional_Tree)
   is
      Resolved : constant Optional_Tree := Resolved_Tree (Expr);
      Access_Type : constant Sym_Ptr :=
        (if Target = null then null else Target.Associated_Symbol);
      Designated : Sym_Ptr;
      Object : Optional_Tree;
      Given : Specified;

      function Is_Renaming (Obj : Optional_Tree) return Boolean is
      --  Return True for a renaming, which a formal object of mode "in out"
      --  is in an instance.  The generic unit does not know the aspect of the
      --  actual object, so the check is made at run time.
         Sym : constant Sym_Ptr :=
           (if Tree_Ptr_Of (Obj).all in Identifier.Tree
            then Strict_Ada.Name_Symbol (Obj, From) else null);
      begin
         return Sym /= null and then Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
           and then Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Is_Ref;
      end Is_Renaming;

      function Is_Unspecified_Formal (Obj : Optional_Tree) return Boolean is
      --  Return True for a formal object without the aspect, in the generic
      --  unit itself
         Sym : constant Sym_Ptr :=
           (if Tree_Ptr_Of (Obj).all in Identifier.Tree
            then Strict_Ada.Name_Symbol (Obj, From) else null);
      begin
         return Sym /= null and then Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
           and then Obj_Decl.Tree
             (Tree_Ptr_Of (Sym.Definition).all).Is_Generic_Formal
           and then not Obj_Decl.Tree
             (Tree_Ptr_Of (Sym.Definition).all).Is_Ref
           and then Of_Formal_Object
             (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all),
              Sym.Enclosing_Region) = Nothing;
      end Is_Unspecified_Formal;

      function Its_Type return Optional_Tree is
        (Selection.Make
           (Prefix => Identifier.Make ("Standard", Find_Source_Pos (Object)),
            Selector =>
              Identifier.Make ("Boolean", Find_Source_Pos (Object))));

      function Boolean_Value (B : Boolean) return Optional_Tree is
        (Strict_Ada.Qualified
           (Its_Type, Identifier.Make
              ((if B then "#True" else "#False"), Find_Source_Pos (Object)),
            Find_Source_Pos (Object)));

      function Check_Of (Is_Constrained : Optional_Tree)
        return Optional_Tree is
      --  Return a call that raises Constraint_Error if the value of
      --  Is_Constrained is not that for the access type
        (if Sem_Info (Resolved) = null
           or else Sem_Info (Resolved).all not in Call_Semantic_Info'Class
         then Null_Optional_Tree
         else Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Qualified_Name.Make
              (Prefix => Its_Type,
               Id => Identifier.Make
                 ("""check_range""", Find_Source_Pos (Object))),
            Operands => Lists.Make
              ((Is_Constrained, Boolean_Value (Given /= No),
                Boolean_Value (Given /= No))),
            Source_Pos => Find_Source_Pos (Object)));
   begin
      Check := Null_Optional_Tree;
      if Access_Type = null or else Is_Null (Resolved)
        or else Tree_Ptr_Of (Resolved).all not in Invocation.Tree
        or else Is_Null (Invocation.Tree (Tree_Ptr_Of (Resolved).all).Prefix)
        or else Subtree_Image
          (Invocation.Tree (Tree_Ptr_Of (Resolved).all).Prefix) not in
            """access_to""" | "Access_Values::""access_to"""
      then
         return;
      end if;
      Designated := Strict_Ada.Designated_Type (Access_Type);
      if Designated = null or else Is_Definite_By_Constraint (Designated) then
         return;
      end if;
      Given := Of_Designated (Access_Type, Designated);
      if Given = Nothing
        and then
          (Strict_Ada.Has_Default_Discriminants (Designated)
           or else not (Strict_Ada.Is_Array (Designated)
                        or else Strict_Ada.Has_Discriminants (Designated)))
      then
         return;
      end if;
      Object := Lists.Nth_Element
        (Invocation.Tree (Tree_Ptr_Of (Resolved).all).Operands, 1);
      if Is_In_Instance (From) and then not Is_Renaming (Object) then
         return;
      elsif Is_Unspecified_Formal (Object) then
         return;  --  This is checked in an instance
      end if;
      case Constrained_Aspect (Object, From).Value is
         when Is_True =>
            if Given = No then
               if Is_In_Instance (From) then
                  Check := Check_Of (Boolean_Value (True));
               else
                  Sem_Error
                    (Subtree_Image (Object) & " is constrained, but the "
                     & "objects that " & Sym_Name (Access_Type)
                     & " designates are not (RM 3.10.2 (27.1))",
                     Find_Source_Pos (Object));
               end if;
            end if;
         when Is_False =>
            if Given /= No then
               if Is_In_Instance (From) then
                  Check := Check_Of (Boolean_Value (False));
               else
                  Sem_Error
                    (Subtree_Image (Object) & " is not constrained, but the "
                     & "objects that " & Sym_Name (Access_Type)
                     & " designates are (RM 3.10.2 (27.1))",
                     Find_Source_Pos (Object));
               end if;
            end if;
         when Of_Formal | Of_Object =>
            --  Only known at run time: check the value of Object'Constrained
            Check := Check_Of
              (Property.Make
                 (Operand => Strict_Ada.Unresolved_Copy (Object),
                  Property_Id => Identifier.Make
                    ("@Constrained", Find_Source_Pos (Object)),
                  Source_Pos => Find_Source_Pos (Object)));
      end case;
   end Check_Access;

   procedure Check_Access_Constraint (Sym : Sym_Ptr) is
      Access_Type : constant Sym_Ptr := Strict_Ada.Parent (Sym);
      Designated : constant Sym_Ptr :=
        (if Access_Type = null then null
         else Strict_Ada.Designated_Type (Access_Type));
   begin
      if Designated /= null
        and then (Strict_Ada.Hidden (Sym, "First_1") /= null
                  or else Strict_Ada.Hidden (Sym, "Constraint") /= null)
        and then Of_Designated (Access_Type, Designated) = No
      then
         Sem_Error
           ("a constraint is not allowed here, since the objects that "
            & Sym_Name (Access_Type) & " designates are not constrained "
            & "(RM 3.6.1 (5))", Find_Source_Pos (Sym.Definition));
      end if;
   end Check_Access_Constraint;

   function Aspect_Of
     (Name : Optional_Tree; From : Region_Ptr; Depth : Natural)
      return Object_Aspect
   is
      function Of_Subtype (Sym : Sym_Ptr) return Object_Aspect is
      --  Return the aspect for a component of subtype Sym
        (if Of_Type (Sym) = Yes then Pinned
         elsif Of_Type (Sym) = No then Never
         elsif Is_Unconstrained_Array (Sym) or else Can_Change (Sym)
           or else (Sym /= null and then Strict_Ada.Is_Class_Wide_Subtype (Sym))
           or else
             (Strict_Ada.Has_Discriminants (Sym)
              and then not Strict_Ada.Is_Constrained (Sym)
              and then not Strict_Ada.Has_Default_Discriminants (Sym))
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
            return
              (case Of_Parameter
                 (Param_Decl.Tree (Tree_Ptr_Of (Obj.Definition).all),
                  Obj.Enclosing_Region)
               is
                 when Yes     => Pinned,
                 when No      => Never,
                 when Nothing => (Of_Formal, Obj, Is_Pinned => False));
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
                  elsif Decl.Is_Generic_Formal
                    and then Of_Formal_Object
                      (Decl, Obj.Enclosing_Region) = Yes
                  then Pinned
                  else Aspect_Of
                    (Decl.Obj_Value, Obj.Enclosing_Region, Depth + 1));
            elsif Decl.Is_Generic_Formal
              and then
                (Is_Unconstrained_Array (Its_Subtype)
                 or else Is_Class_Wide (Decl.Obj_Type)
                 or else
                   (Strict_Ada.Has_Discriminants (Its_Subtype)
                    and then not Can_Change (Its_Subtype)))
              and then Of_Formal_Object
                (Decl, Obj.Enclosing_Region) = Nothing
            then
               --  The actual might be constrained
               return Always;
            elsif Is_Component (Obj) and then Not_Null (Decl.Constraint) then
               return Always;
            elsif Is_Definite_By_Constraint (Its_Subtype)
              and then not Is_Class_Wide (Decl.Obj_Type)
            then
               return Always;
            elsif Given_Value
              (Decl.Constrained_Aspect, Obj.Enclosing_Region) /= Nothing
            then
               return
                 (if Given_Value
                    (Decl.Constrained_Aspect, Obj.Enclosing_Region) = Yes
                  then Pinned else Never);
            elsif Of_Type (Its_Subtype) /= Nothing then
               return Of_Subtype (Its_Subtype);
            elsif Is_Component (Obj) then
               return
                 (if Not_Null (Decl.Constraint) then Always
                  elsif Is_Class_Wide (Decl.Obj_Type) then Never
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

   function Renames_Constrained
     (Name : Optional_Tree; From : Region_Ptr) return Boolean
   is
      Target : Optional_Tree := Name;
      Region : Region_Ptr := From;
      Sym    : Sym_Ptr;
      Is_Renamed : Boolean := False;
   begin
      for I in 1 .. Max_Depth loop
         exit when Is_Null (Target)
           or else Tree_Ptr_Of (Target).all not in
             Identifier.Tree | Selection.Tree;
         Sym := Strict_Ada.Name_Symbol (Target, Region);
         exit when Sym = null or else Is_Null (Sym.Definition)
           or else Tree_Ptr_Of (Sym.Definition).all not in Obj_Decl.Tree
           or else not Obj_Decl.Tree
             (Tree_Ptr_Of (Sym.Definition).all).Is_Ref
           or else Is_Null
             (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value);
         Is_Renamed := True;
         Target :=
           Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value;
         Region := Sym.Enclosing_Region;
      end loop;
      return Is_Renamed
        and then
          (Is_Definite_By_Constraint (Strict_Ada.Subtype_Of (Target, Region))
           or else
             (Tree_Ptr_Of (Target).all in Selection.Tree
              and then Constrained_Aspect (Target, Region).Value = Is_True));
              --  Perhaps a component with a constraint of its own
   end Renames_Constrained;

   procedure Check_Part
     (Name : Optional_Tree; From : Region_Ptr; For_Access : Boolean;
      In_Generic_Body : Boolean;
      Is_Limited : not null access function
        (Of_Type : Type_Sem_Ptr) return Boolean)
   is
      Done : Boolean := False;
      --  True if there was something to report

      function Designated_By_Value
        (Value : Optional_Tree; From : Region_Ptr := Check_Part.From)
         return Sym_Ptr is
      --  Return the designated subtype if Value is an access value, else null
         Its_Type : constant Sym_Ptr := Strict_Ada.Extended_Type (Value, From);
      begin
         return
           (if Its_Type /= null then Strict_Ada.Designated_Type (Its_Type)
            else Strict_Ada.Extended_Type   --  An anonymous access type
              (Invocation.Make
                 (Kind => Invocation.Operation_Call,
                  Prefix => Identifier.Make
                    ("""deref""", Find_Source_Pos (Value)),
                  Operands => Lists.Make ((1 => Value)),
                  Source_Pos => Find_Source_Pos (Value)), From));
      end Designated_By_Value;

      function Is_Access
        (Obj : Optional_Tree; From : Region_Ptr := Check_Part.From)
         return Boolean is
        (Designated_By_Value (Obj, From) /= null);
      --  Return True if there is an implicit dereference of Obj

      function Is_Conversion (Obj : Optional_Tree) return Boolean is
        (Tree_Ptr_Of (Obj).all in Invocation.Tree
         and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Obj).all).Prefix)
         and then Lists.Length
           (Invocation.Tree (Tree_Ptr_Of (Obj).all).Operands) = 1
         and then Strict_Ada.Type_Symbol
           (Invocation.Tree (Tree_Ptr_Of (Obj).all).Prefix, From) /= null);
      --  Return True for a view conversion or qualified expression

      function Formal_Class (Sym : Sym_Ptr) return Type_Decl.Formal_Class is
        (if In_Generic_Body and then Sym /= null
           and then Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Type_Decl.Tree
         then Type_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Info.Class
         else Type_Decl.Not_Formal);

      function Is_Formal_Derived (Sym : Sym_Ptr) return Boolean is
        (Type_Decl."=" (Formal_Class (Sym), Type_Decl.Formal_Derived)
         and then not Strict_Ada.Is_Tagged (Sym));
      --  The actual type can have defaults for its discriminants

      function Is_Limited_Object
        (Obj : Optional_Tree; From : Region_Ptr := Check_Part.From)
         return Boolean is
         Its_Type : constant Sym_Ptr := Strict_Ada.Extended_Type (Obj, From);
      begin
         return Its_Type /= null and then Its_Type.Sem_Info /= null
           and then Its_Type.Sem_Info.all in Type_Semantic_Info'Class
           and then Is_Limited (Type_Sem_Ptr (Its_Type.Sem_Info));
      end Is_Limited_Object;

      function Is_Part_Of_Nonlimited
        (Obj : Optional_Tree; From : Region_Ptr := Check_Part.From)
         return Boolean is
      --  Return True if Obj is a component of an object that can be assigned
         T : Trees.Tree'Class renames Tree_Ptr_Of (Obj).all;
         Sym : constant Sym_Ptr :=
           (if T in Identifier.Tree
            then Strict_Ada.Name_Symbol (Obj, From) else null);
         Whole : constant Optional_Tree :=
           (if T in Selection.Tree
              and then Strict_Ada.Extended_Type
                (Selection.Tree (T).Prefix, From) /= null
            then Selection.Tree (T).Prefix
            elsif T in Invocation.Tree and then not Is_Dereference (Obj)
              and then Not_Null (Invocation.Tree (T).Prefix)
              and then Strict_Ada.Type_Symbol
                (Invocation.Tree (T).Prefix, From) = null
            then Invocation.Tree (T).Prefix
            else Null_Optional_Tree);
      begin
         if Sym /= null and then Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
           and then Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Is_Ref
           and then Not_Null
             (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value)
         then
            --  A renaming
            return Is_Part_Of_Nonlimited
              (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value,
               Sym.Enclosing_Region);
         end if;
         return Not_Null (Whole)
           and then (Is_Access (Whole, From)
                     or else Strict_Ada.Is_Variable (Whole, From))
           and then
             ((not Is_Limited_Object (Whole, From)
               and then not
                 (Is_Access (Whole, From)
                  and then Strict_Ada.Designates_Constant (Whole, From)))
              or else
                (not Is_Access (Whole, From)
                 and then Is_Part_Of_Nonlimited (Whole, From)));
      end Is_Part_Of_Nonlimited;

      function Is_Formal_Object (Obj : Optional_Tree) return Boolean is
      --  Return True for a formal object of mode "in out"
         Sym : constant Sym_Ptr :=
           (if Tree_Ptr_Of (Obj).all in Identifier.Tree
            then Strict_Ada.Name_Symbol (Obj, From) else null);
      begin
         return Sym /= null and then Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
           and then Obj_Decl.Tree
             (Tree_Ptr_Of (Sym.Definition).all).Is_Generic_Formal;
      end Is_Formal_Object;

      function Is_Known (Obj : Optional_Tree; Is_Array : Boolean := False)
        return Boolean
      is
      --  Return True if Obj, or Obj.all if Obj is an access value, is known to
      --  be constrained.  Is_Array is True for an array or a class-wide
      --  object.  If one of these, or an object of a type with discriminants
      --  but without defaults, is a formal parameter without the aspect, then
      --  it is allowed as in Ada 2022.
         T : Trees.Tree'Class renames Tree_Ptr_Of (Obj).all;
         Is_Implicit : constant Boolean :=
           not Is_Dereference (Obj) and then Is_Access (Obj);
         Access_Value : constant Optional_Tree :=
           (if Is_Implicit then Obj
            elsif Is_Dereference (Obj)
            then Lists.Nth_Element (Invocation.Tree (T).Operands, 1)
            else Null_Optional_Tree);
         Access_Type, Designated : Sym_Ptr;
         Aspect : Object_Aspect;
      begin
         if Is_Conversion (Obj) then
            return Is_Definite_By_Constraint
              (Strict_Ada.Type_Symbol (Invocation.Tree (T).Prefix, From))
              or else Is_Known
                (Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                 Is_Array);
         elsif Not_Null (Access_Value) then
            Access_Type := Strict_Ada.Extended_Type (Access_Value, From);
            Designated := Designated_By_Value (Access_Value);
            if Designated = null or else Is_Definite_By_Constraint (Designated)
              or else
                (not Is_Array
                 and then Designated.Sem_Info /= null
                 and then Designated.Sem_Info.all in
                   Type_Semantic_Info'Class
                 and then Is_Limited (Type_Sem_Ptr (Designated.Sem_Info)))
            then
               return True;
            elsif Is_Formal_Derived (Designated) then
               return False;
            end if;
            case Of_Designated (Access_Type, Designated) is
               when Yes => return True;
               when No  => return False;
               when Nothing =>
                  return Is_Array or else not Can_Change (Designated)
                    or else
                      (Is_Pool_Specific (Access_Type)
                       and then not Type_Decl."="
                         (Formal_Class (Access_Type), Type_Decl.Formal_Access)
                       and then not Has_Constrained_Partial_View
                         (Designated));
            end case;
         elsif not Strict_Ada.Is_Variable (Obj, From)
           or else (not Is_Array and then Is_Limited_Object (Obj))
         then
            return True;
         elsif not Is_Array
           and then Is_Formal_Derived (Strict_Ada.Extended_Type (Obj, From))
         then
            return False;
         elsif Is_Formal_Object (Obj) then
            return
              (case Of_Formal_Object
                 (Obj_Decl.Tree (Tree_Ptr_Of (Strict_Ada.Name_Symbol
                    (Obj, From).Definition).all),
                  Strict_Ada.Name_Symbol (Obj, From).Enclosing_Region)
               is
                 when Yes => True,
                 when No  => False,
                 when Nothing => Is_Array
                   or else not Can_Change (Strict_Ada.Declared_Type
                     (Strict_Ada.Extended_Type (Obj, From))));
                 --  The constraint of its named subtype does not count
         end if;
         Aspect := Constrained_Aspect (Obj, From);
         return
           (case Aspect.Value is
              when Is_True => not Aspect.Is_Pinned
                or else not Is_Part_Of_Nonlimited (Obj),
              when Is_False | Of_Object => False,
              when Of_Formal => Is_Array
                or else not Can_Change (Strict_Ada.Extended_Type (Obj, From)));
                --  As in Ada 2022
      end Is_Known;

      function Image (OT : Optional_Tree) return String is
         Result : constant String := Subtree_Image (OT);
      begin
         if Tree_Ptr_Of (OT).all in Selection.Tree then
            return Image (Selection.Tree (Tree_Ptr_Of (OT).all).Prefix) & "."
              & Subtree_Image (Selection.Tree (Tree_Ptr_Of (OT).all).Selector);
         elsif Is_Dereference (OT) then
            return Image (Lists.Nth_Element
              (Invocation.Tree (Tree_Ptr_Of (OT).all).Operands, 1)) & ".all";
         end if;
         return
           (if Result'Length > 0 and then Result (Result'First) = '!'
            then Result (Result'First + 1 .. Result'Last) else Result);
      end Image;

      procedure Report (What : String; Obj : Optional_Tree) is
      begin
         Done := True;
         Sem_Error
           ((if For_Access then "the attribute Access is not allowed for "
             else "the renaming is not allowed, since it is of ")
            & What & " " & Image (Obj) & ", which is not known to be "
            & "constrained (RM "
            & (if For_Access then "3.10.2 (26/3))" else "8.5.1 (5/5))"),
            Find_Source_Pos (Name));
      end Report;

      procedure Look_At (Part : Optional_Tree) is
      --  Check whether Part can vanish
         Comp, Whole_Type : Sym_Ptr;
         Prefix : Optional_Tree;
      begin
         if Is_Null (Part) or else Done then
            return;
         elsif Tree_Ptr_Of (Part).all in Selection.Tree then
            Prefix := Selection.Tree (Tree_Ptr_Of (Part).all).Prefix;
            Whole_Type :=
              (if Is_Access (Prefix) then Designated_By_Value (Prefix)
               else Strict_Ada.Extended_Type (Prefix, From));
            if Whole_Type = null then
               return;  --  The name of a package
            end if;
            Comp := Strict_Ada.Component
              (Whole_Type, Selection.Tree (Tree_Ptr_Of (Part).all).Selector);
            if Comp /= null and then Not_Null (Comp.Definition)
              and then Tree_Ptr_Of (Comp.Definition).all in Obj_Decl.Tree
              and then
                (Not_Null (Obj_Decl.Tree
                   (Tree_Ptr_Of (Comp.Definition).all).Presence)
                 or else Not_Null (Obj_Decl.Tree
                   (Tree_Ptr_Of (Comp.Definition).all).Constraint))
              and then not Is_Known (Prefix)
            then
               Report ("a part that depends on a discriminant of", Prefix);
               return;
            end if;
            if Is_Conversion (Prefix)
              and then Strict_Ada.Is_Tagged (Whole_Type)
            then
               declare
                  Object : constant Optional_Tree := Lists.Nth_Element
                    (Invocation.Tree (Tree_Ptr_Of (Prefix).all).Operands, 1);
                  Root : constant Sym_Ptr :=
                    Strict_Ada.Extended_Type (Object, From);
               begin
                  if Root /= null
                    and then Strict_Ada.Component
                      (Root, Selection.Tree
                         (Tree_Ptr_Of (Part).all).Selector) = null
                    and then not Is_Known (Object, Is_Array => True)
                  then
                     Report ("a part, which the root type does not have, of",
                             Object);
                     return;
                  end if;
               end;
            end if;
         elsif Tree_Ptr_Of (Part).all in Invocation.Tree
           and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Part).all).Prefix)
           and then not Is_Dereference (Part)
         then
            if Is_Conversion (Part) then
               Look_At (Lists.Nth_Element
                 (Invocation.Tree (Tree_Ptr_Of (Part).all).Operands, 1));
               return;
            end if;
            Prefix := Invocation.Tree (Tree_Ptr_Of (Part).all).Prefix;
            Whole_Type :=
              (if Is_Access (Prefix) then Designated_By_Value (Prefix)
               else Strict_Ada.Extended_Type (Prefix, From));
            if Whole_Type = null then
               return;
            elsif not Strict_Ada.Is_Array (Whole_Type) then
               return;
            elsif not Is_Known (Prefix, Is_Array => True) then
               Report ("a part of the array", Prefix);
               return;
            end if;
         else
            return;
         end if;
         if not Is_Access (Prefix) then
            Look_At (Prefix);
         end if;
      end Look_At;
   begin
      if Is_Null (Name) or else Is_In_Instance (From) then
         return;
      end if;
      Look_At (Name);
      if For_Access and then not Done
        and then Tree_Ptr_Of (Name).all in Selection.Tree | Invocation.Tree
        and then Constrained_Aspect (Name, From) = Pinned
        and then not Is_Dereference (Name)
        and then Is_Part_Of_Nonlimited (Name)
      then
         Report ("the component", Name);
      end if;
   end Check_Part;

   function Params_Match
     (Left : Optional_Tree; Left_From : Region_Ptr;
      Right : Optional_Tree; Right_From : Region_Ptr) return Boolean is
     (Is_Null (Left) or else Is_Null (Right)
      or else Tree_Ptr_Of (Left).all not in Param_Decl.Tree
      or else Tree_Ptr_Of (Right).all not in Param_Decl.Tree
      or else Of_Parameter
        (Param_Decl.Tree (Tree_Ptr_Of (Left).all), Left_From) =
          Of_Parameter
            (Param_Decl.Tree (Tree_Ptr_Of (Right).all), Right_From));

   procedure Check_Conformance
     (Its_Body, Spec : Optional_Tree; From, Spec_From : Region_Ptr)
   is
      Left : Lists.List renames Operation.Tree
        (Tree_Ptr_Of (Its_Body).all).Operation_Inputs;
      Right : Lists.List renames Operation.Tree
        (Tree_Ptr_Of (Spec).all).Operation_Inputs;
   begin
      if Lists.Length (Left) = Lists.Length (Right) then
         for I in 1 .. Lists.Length (Left) loop
            if not Params_Match
              (Lists.Nth_Element (Left, I), From,
               Lists.Nth_Element (Right, I), Spec_From)
            then
               Sem_Error
                 ("the aspect Constrained of parameter "
                  & Subtree_Image (Param_Decl.Tree (Tree_Ptr_Of
                      (Lists.Nth_Element (Left, I)).all).Name)
                  & " is not the same as in the declaration of the "
                  & "subprogram (RM 4.9.1 (2/5), 6.3.1 (18/3))",
                  Find_Source_Pos (Param_Decl.Tree (Tree_Ptr_Of
                    (Lists.Nth_Element (Left, I)).all).Param_Type));
               return;
            end if;
         end loop;
      end if;
   end Check_Conformance;

   function Same_Aspect (Left, Right : Sym_Ptr) return Boolean is
     (Of_Type (Left) = Of_Type (Right));

   function Is_Flexible (Sym : Sym_Ptr) return Boolean is
     (Of_Type (Sym) = No);

   function Aspect_Of_Actual
     (Name : Optional_Tree; From : Region_Ptr) return Object_Aspect is
     (Of_Formal, Strict_Ada.Name_Symbol (Name, From), Is_Pinned => False);

   procedure Check_Match
     (Formal : Specified; Name : String; Actual : Optional_Tree;
      From : Region_Ptr; Is_Object : Boolean) is
   --  Complain if the aspect of Actual is known and contradicts Formal, which
   --  is that of a formal parameter or object called Name.  Only a formal
   --  object that has to be constrained cannot have an actual that is not.
      Value : constant Aspect_Value :=
        (if Formal = Nothing then Of_Formal
         else Constrained_Aspect (Actual, From).Value);
      Image : constant String := Subtree_Image (Actual);
      Actual_Name : constant String :=
        Image ((if Image (Image'First) = '!' then Image'First + 1
                else Image'First) .. Image'Last);
      --  The actual parameters of an instance are marked with "!"
   begin
      if Formal = No and then Value = Is_True
        and then Ada.Strings.Fixed.Index (Image, "X@Copy") = 0
        --  The error was reported for the original of the copy
      then
         Sem_Error
           (Actual_Name & " is constrained, but the aspect "
            & "Constrained of " & Name & " is False ("
            & (if Is_Object then "RM 12.4 (8.4))" else "RM 6.4.1 (5.5))"),
            Find_Source_Pos (Actual));
      elsif Is_Object and then Formal = Yes and then Value = Is_False then
         Sem_Error
           (Actual_Name & " is not constrained, but the aspect "
            & "Constrained of " & Name & " is True (RM 12.4 (8.4))",
            Find_Source_Pos (Actual));
      end if;
   end Check_Match;

   procedure Check_Formal_Object (T : Obj_Decl.Tree; From : Region_Ptr) is
   begin
      if T.Is_Generic_Formal and then T.Is_Ref and then Not_Null (T.Obj_Value)
      then
         Check_Match
           (Of_Formal_Object (T, From), Strings.To_String (T.Name.Str),
            T.Obj_Value, From, Is_Object => True);
      end if;
   end Check_Formal_Object;

   procedure Check_Call (Expr : Optional_Tree; From : Region_Ptr) is
      Info : constant Sem_Ptr :=
        (if Is_Null (Resolved_Tree (Expr)) then null
         else Underlying_Sem_Info (Resolved_Tree (Expr)));
      Callee : Operation_Sem_Ptr;
      Call, Actual, Formal : Optional_Tree;
   begin
      if Info = null or else Info.all not in Call_Semantic_Info'Class
        or else Is_In_Instance (From) or else Sem_Info (Expr) = null
      then
         return;
      end if;
      Callee := Call_Sem_Ptr (Info).Op_Sem;
      Call := Sem_Ptr (Sem_Info (Expr)).Definition;
      if Is_Null (Call) or else Tree_Ptr_Of (Call).all not in Invocation.Tree
      then
         Call := Expr;
      end if;
      if Tree_Ptr_Of (Call).all not in Invocation.Tree
        or else Callee = null or else Is_Null (Callee.Definition)
        or else Num_Hidden_Parameters (Callee) = 0
      then
         return;
      end if;
      declare
         Actuals : Lists.List renames
           Invocation.Tree (Tree_Ptr_Of (Call).all).Operands;
         Inputs : Lists.List renames Operation.Tree
           (Tree_Ptr_Of (Declaration_Of (Callee)).all).Operation_Inputs;
      begin
         for I in 1 .. Lists.Length (Actuals) loop
            Actual := Lists.Nth_Element (Actuals, I);
            Formal := Null_Optional_Tree;
            for J in 1 .. Lists.Length (Inputs) loop
               if Not_Null (Actual)
                 and then Tree_Ptr_Of (Lists.Nth_Element (Inputs, J)).all in
                   Param_Decl.Tree
                 and then
                   (if Tree_Ptr_Of (Actual).all in Reference.Tree
                    then Subtree_Image
                        (Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                           (Inputs, J)).all).Name) = Subtree_Image
                        (Reference.Tree (Tree_Ptr_Of (Actual).all).Key)
                    else I = J)
               then
                  Formal := Lists.Nth_Element (Inputs, J);
                  if Has_Hidden_Parameter (Callee, J) then
                     Check_Match
                       (Of_Parameter
                          (Param_Decl.Tree (Tree_Ptr_Of (Formal).all),
                           Param_Sem_Ptr (Sem_Info (Formal))
                             .Associated_Symbol.Enclosing_Region),
                        Subtree_Image
                          (Param_Decl.Tree (Tree_Ptr_Of (Formal).all).Name),
                        (if Tree_Ptr_Of (Actual).all in Reference.Tree
                         then Reference.Tree
                           (Tree_Ptr_Of (Actual).all).Referent
                         else Actual),
                        From, Is_Object => False);
                  end if;
               end if;
            end loop;
         end loop;
      end;
   end Check_Call;

   function Entry_Test (Op_Sem : Operation_Sem_Ptr) return Optional_Tree is
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Op_Sem.Definition).all);
      Pos : Source_Positions.Source_Position;
      Result : Optional_Tree;

      function Its_Type return Optional_Tree is
        (Selection.Make
           (Prefix => Identifier.Make ("Standard", Pos),
            Selector => Identifier.Make ("Boolean", Pos)));

      function Its_False return Optional_Tree is
        (Strict_Ada.Qualified
           (Its_Type, Identifier.Make ("#False", Pos), Pos));

      Test : Optional_Tree;
   begin
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         if Has_Hidden_Parameter (Op_Sem, I) then
            declare
               Param : Param_Decl.Tree renames Param_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element
                    (Op.Operation_Inputs, I)).all);
            begin
               if Of_Parameter
                 (Param, Param_Sem_Ptr (Param.Sem_Info)
                    .Associated_Symbol.Enclosing_Region) = No
               then
                  Pos := Find_Source_Pos (Param.Name);
                  Test := Unary.Make
                    (Operator => Unary.Not_Op,
                     Operand => Invocation.Make
                       (Kind => Invocation.Operation_Call,
                        Prefix => Qualified_Name.Make
                          (Prefix => Its_Type,
                           Id => Identifier.Make ("""check_range""", Pos)),
                        Operands => Lists.Make
                          ((Property.Make
                              (Operand => Copy_Tree (Param.Name),
                               Property_Id => Identifier.Make
                                 ("@Constrained_Actual", Pos),
                               Source_Pos => Pos),
                            Its_False, Its_False)),
                        Source_Pos => Pos));
                  Result :=
                    (if Is_Null (Result) then Test
                     else Binary.Make
                       (Operator => Binary.And_Then_Op,
                        Left_Operand => Result,
                        Right_Operand => Test,
                        Source_Pos => Pos));
               end if;
            end;
         end if;
      end loop;
      return Result;
   end Entry_Test;

end PSC.Trees.Semantics.Unconstrained;
