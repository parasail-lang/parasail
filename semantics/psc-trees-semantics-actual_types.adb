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

with Ada.Characters.Handling;
with Ada.Strings.Fixed;

with PSC.Source_Positions;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Lists;
with PSC.Trees.Module;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
with PSC.Trees.Property;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Semantics.Interface_Rules;
with PSC.Trees.Semantics.Preelaboration;
with PSC.Trees.Semantics.Strict_Ada;
with PSC.Trees.Semantics.Unconstrained;
package body PSC.Trees.Semantics.Actual_Types is

   use Symbols;

   use type Type_Decl.Formal_Class;
   use type Module.Category_Enum;

   function Is_Default (T : Type_Decl.Tree) return Boolean is
      Name : constant String := Subtree_Image (T.Name);
   begin
      return Name'Length > Default_Suffix'Length
        and then Name (Name'Last - Default_Suffix'Length + 1 .. Name'Last) =
          Default_Suffix;
   end Is_Default;

   function Formal_Name (T : Type_Decl.Tree) return String is
      Name : constant String := Subtree_Image (T.Name);
   begin
      return
        (if Is_Default (T)
         then Name (Name'First .. Name'Last - Default_Suffix'Length)
         else Name);
   end Formal_Name;

   function Is_Checked_Before (T : Type_Decl.Tree) return Boolean is
     (Not_Null (T.Formal) and then Not_Null (T.Default)
      and then not Is_Default (T));

   function Is_Before (Left, Right : Source_Positions.Source_Position)
     return Boolean is
      use type Strings.U_String_Index, Source_Positions.Line_Number,
        Source_Positions.Column_Number;
   begin
      return Left.File = Right.File
        and then (Left.Line < Right.Line
                  or else (Left.Line = Right.Line
                           and then Left.Col < Right.Col));
   end Is_Before;

   procedure Check_Name
     (T : Type_Decl.Tree; From : Region_Ptr; Is_Ok : out Boolean) is
      Sym : Sym_Ptr;
      Mark : Optional_Tree;
   begin
      Is_Ok := True;
      if Is_Null (T.Formal) or else Is_Null (T.Type_Definition)
        or else Is_Checked_Before (T)
      then
         return;
      end if;
      Mark := Qualifier.Unqualified_Tree (T.Type_Definition);
      Sym := Strict_Ada.Type_Symbol (Mark, From);
      if Sym = null then
         if Strict_Ada.Denotes_Package (Mark, From) then
            Is_Ok := False;
            Sem_Error
              (Mark, "the "
               & (if Is_Default (T) then "default" else "actual parameter")
               & " for " & Formal_Name (T) & " must be a type");
         end if;
      elsif Is_Default (T) and then Sym.Enclosing_Region = From
        and then Tree_Ptr_Of (Mark).all in Identifier.Tree
      then
         if Sym_Name (Sym) = Formal_Name (T) then
            Is_Ok := False;
            Sem_Error
              (Mark, "the default for " & Formal_Name (T)
               & " cannot be this type itself");
         elsif Is_Before (Find_Source_Pos (Mark), Sym.Source_Pos) then
            Is_Ok := False;
            Sem_Error
              (Mark, """" & Subtree_Image (Mark)
               & """ is not visible, since it is declared later");
         end if;
      end if;
   end Check_Name;

   ------------------------- Matching -------------------------

   type Class_Of_Type is
     (Not_Known, Enumeration, Signed, Modular, Floating, Ordinary_Fixed,
      Decimal, An_Array, An_Access, A_Record, An_Interface, Concurrent,
      A_Private_Type, Class_Wide, Incomplete);

   subtype Discrete is Class_Of_Type range Enumeration .. Modular;

   type View is record
      Class : Class_Of_Type := Not_Known;
      Sym   : Sym_Ptr;
      --  The type that has the declaration that Class is from
      Unit  : Optional_Tree;
      --  The module of a private type, a record type and so on, or null
   end record;
   --  What is known of a type at a certain place

   Max_Chain : constant := 100;
   --  Limit for chains of types, in case one is derived from itself

   function Declaration (Sym : Sym_Ptr) return Optional_Tree is
     (if Sym = null or else Is_Null (Sym.Definition)
        or else Tree_Ptr_Of (Sym.Definition).all not in Type_Decl.Tree
      then Null_Optional_Tree
      else Sym.Definition);

   function Info_Of (Sym : Sym_Ptr) return Type_Decl.Formal_Info is
   --  Return what is known of a formal type, within the generic unit
     (if Is_Null (Declaration (Sym)) then (others => <>)
      else Type_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Info);

   function Partial_Module (Sym : Sym_Ptr; Place : Region_Ptr)
     return Optional_Tree is
   --  Return the module of the private type or private extension that Sym
   --  completes, if the full declaration is not visible in region Place, or
   --  else null
      Decl : constant Optional_Tree := Declaration (Sym);
      Partial, Def : Optional_Tree;
   begin
      if Not_Null (Decl) then
         Partial := Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Partial_View;
      end if;
      if Is_Null (Partial)
        or else Region_Encloses_Region
          (Encloser => Sym.Enclosing_Region, Enclosed => Place)
      then
         return Null_Optional_Tree;
      end if;
      Def := Qualifier.Unqualified_Tree
        (Type_Decl.Tree (Tree_Ptr_Of (Partial).all).Type_Definition);
      return Invocation.Tree (Tree_Ptr_Of (Def).all).Prefix;
   end Partial_Module;

   function Class_In_Standard (Name : String) return Class_Of_Type is
     (if Name in "boolean" | "character" | "wide_character"
        | "wide_wide_character" then Enumeration
      elsif Name in "integer" | "natural" | "positive" | "long_integer"
        | "short_integer" | "long_long_integer" then Signed
      elsif Name in "float" | "short_float" | "long_float" then Floating
      elsif Name = "duration" then Ordinary_Fixed
      elsif Name in "string" | "wide_string" | "wide_wide_string"
      then An_Array
      else Not_Known);

   function Class_Of_Definition (Def : Optional_Tree) return Class_Of_Type is
   --  Def is the definition of a type; see Make_Type in ada_strict.y
   begin
      if Tree_Ptr_Of (Def).all in Operation.Tree then
         return An_Access;
      elsif Tree_Ptr_Of (Def).all not in Qualified_Name.Tree then
         return Not_Known;
      end if;
      declare
         Name : Qualified_Name.Tree renames
           Qualified_Name.Tree (Tree_Ptr_Of (Def).all);
         Id   : constant String := Subtree_Image (Name.Id);
      begin
         if Tree_Ptr_Of (Name.Prefix).all not in Invocation.Tree then
            return Not_Known;
         end if;
         return
           (if Id = "Integer" then Signed
            elsif Id = "Modular" then Modular
            elsif Id = "Float" then Floating
            elsif Id = "Fixed"
            then
              (if Lists.Length (Invocation.Tree
                 (Tree_Ptr_Of (Name.Prefix).all).Operands) = 2
               then Decimal else Ordinary_Fixed)
            elsif Id = "Enum" then Enumeration
            elsif Id = "Array_Type" then An_Array
            elsif Id = "Access_Type" then An_Access
            else Not_Known);
      end;
   end Class_Of_Definition;

   function Definition_Of (Sym : Sym_Ptr) return Optional_Tree is
     (if Is_Null (Declaration (Sym)) then Null_Optional_Tree
      else Type_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all)
        .Type_Definition);

   function Is_Class_Wide (Sym : Sym_Ptr) return Boolean
     renames Strict_Ada.Is_Class_Wide_Subtype;

   function Is_Class_Wide_Mark (Mark : Optional_Tree) return Boolean is
     (Strict_Ada.Is_Class_Wide (Mark)
      or else
        (Tree_Ptr_Of (Mark).all in Qualifier.Tree
         and then Qualifier.Tree (Tree_Ptr_Of (Mark).all).Qualifiers
           (Qualifier.Is_Polymorphic)));
   --  Return True for T'Class, however it is represented; see also Bind in
   --  Instances

   function Specific_Type (Mark : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Return the subtype that Mark denotes, or T for T'Class and for a
   --  subtype of that
      Next   : Optional_Tree := Mark;
      Region : Region_Ptr := From;
      Result : Sym_Ptr;
   begin
      for I in 1 .. Max_Chain loop
         if Strict_Ada.Is_Class_Wide (Next) then
            Next := Property.Tree (Tree_Ptr_Of (Next).all).Operand;
         end if;
         Result := Strict_Ada.Type_Symbol (Next, Region);
         exit when Result = null or else not Is_Class_Wide (Result)
           or else Is_Null (Definition_Of (Result));
         Region := Result.Enclosing_Region;
         Next := Qualifier.Unqualified_Tree (Definition_Of (Result));
      end loop;
      return Result;
   end Specific_Type;

   function Denotes_Class_Wide (Mark : Optional_Tree; From : Region_Ptr)
     return Boolean is
     (Is_Class_Wide_Mark (Mark)
      or else
        (Strict_Ada.Type_Symbol (Mark, From) /= null
         and then Is_Class_Wide (Strict_Ada.Type_Symbol (Mark, From))));

   function T_Name (Sym : Sym_Ptr) return Optional_Tree is
     (Type_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Name);
   --  Return the name of a type in its declaration

   function View_Of (Sym : Sym_Ptr; Place : Region_Ptr) return View is
   --  Return what is visible at Place of the type of the subtype Sym
      Next   : Sym_Ptr := Sym;
      From   : Region_Ptr := Place;
      Result : View;
   begin
      if Sym /= null and then Is_Class_Wide (Sym) then
         Next := Specific_Type (T_Name (Sym), Sym.Enclosing_Region);
         return
           ((if Next = null
               or else not Is_Strict_Ada_Region (Next.Enclosing_Region)
             then Not_Known  --  Like Ada.Exceptions.Exception_Id
             else Class_Wide), Sym, Null_Optional_Tree);
      end if;
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Result.Sym := Next;
         if Next.Enclosing_Region.Associated_Symbol /= null
           and then Sym_Name (Next.Enclosing_Region.Associated_Symbol) =
             "Standard"
         then
            Result.Class := Class_In_Standard
              (Ada.Characters.Handling.To_Lower (Sym_Name (Next)));
            return Result;
         end if;
         exit when not Is_Strict_Ada_Region (Next.Enclosing_Region)
           or else Is_Null (Declaration (Next));
         Result.Unit := Partial_Module (Next, From);
         if Not_Null (Result.Unit) then
            Result.Class := A_Private_Type;
            return Result;
         end if;
         case Info_Of (Next).Class is
            when Type_Decl.Formal_Private =>
               Result.Class := A_Private_Type;
               Result.Unit := Strict_Ada.Module_Of (Next);
               return Result;
            when Type_Decl.Formal_Incomplete =>
               Result.Class := Incomplete;
               Result.Unit := Strict_Ada.Module_Of (Next);
               return Result;
            when others => null;
         end case;
         Result.Unit := Strict_Ada.Module_Of (Next);
         if Not_Null (Result.Unit) then
            Result.Class :=
              (case Module.Tree (Tree_Ptr_Of (Result.Unit).all).Category is
                  when Module.Other_Type => Not_Known,
                  when Module.Interface_Category => An_Interface,
                  when Module.Task_Type | Module.Protected_Type => Concurrent,
                  when others => A_Record);
            return Result;
         end if;
         declare
            Def : constant Optional_Tree := Type_Decl.Tree
              (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
         begin
            exit when Is_Null (Def);
            Result.Class :=
              Class_Of_Definition (Qualifier.Unqualified_Tree (Def));
            if Result.Class /= Not_Known then
               return Result;
            end if;
         end;
         if Type_Decl.Tree (Tree_Ptr_Of (Next.Definition).all).Is_New_Type
         then
            --  The parent type is seen from here
            From := Next.Enclosing_Region;
         end if;
         Next := Strict_Ada.Parent (Next);
      end loop;
      return (Not_Known, null, Null_Optional_Tree);
   end View_Of;

   function Is_Tagged (V : View) return Boolean is
     (V.Class in Class_Wide | An_Interface
      or else
        (Not_Null (V.Unit)
         and then
           (Module.Tree (Tree_Ptr_Of (V.Unit).all).Is_Tagged
            or else Module.Tree (Tree_Ptr_Of (V.Unit).all).Category in
              Module.Extension .. Module.Synchronized_Private_Extension
            or else
              (V.Class = Concurrent
               and then Not_Null (Module.Tree
                 (Tree_Ptr_Of (V.Unit).all).Extends_Interface)))));

   function Has_Unknown_Discriminants (Sym : Sym_Ptr; Place : Region_Ptr)
     return Boolean is
      Next : Sym_Ptr := Sym;
      From : Region_Ptr := Place;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null
           or else not Is_Strict_Ada_Region (Next.Enclosing_Region)
           or else Is_Null (Declaration (Next));
         if Info_Of (Next).Has_Unknown then
            return True;
         elsif Not_Null (Partial_Module (Next, From)) then
            if Strict_Ada.Hidden (Next, "Unknown_Discriminants") /= null then
               return True;
            end if;
         end if;
         exit when Strict_Ada.Hidden (Next, "Constrain") /= null;
         if Type_Decl.Tree (Tree_Ptr_Of (Next.Definition).all).Is_New_Type
         then
            From := Next.Enclosing_Region;
         end if;
         Next := Strict_Ada.Record_Parent (Next);
      end loop;
      return False;
   end Has_Unknown_Discriminants;

   function Is_Definite
     (Mark : Optional_Tree; Sym : Sym_Ptr; From, Place : Region_Ptr)
      return Boolean is
     (Unconstrained.Is_Definite (Mark, From)
      and then not Has_Unknown_Discriminants (Sym, Place));

   function Discriminants_Of (Sym : Sym_Ptr) return Lists.List is
   --  Return the parameters of the function that sets the discriminants of a
   --  value of the type; see Discriminant_Functions in ada_strict.y
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Strict_Ada.Hidden (Next, "Constrain") /= null then
            return Operation.Tree (Tree_Ptr_Of (Strict_Ada.Hidden
              (Next, "Constrain").Definition).all).Operation_Inputs;
         end if;
         Next := Strict_Ada.Record_Parent (Next);
      end loop;
      return Lists.Empty_List;
   end Discriminants_Of;

   function Discriminants_Region (Sym : Sym_Ptr) return Region_Ptr is
   --  Return the region in which these parameters are declared
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Strict_Ada.Hidden (Next, "Constrain") /= null then
            return Next.Enclosing_Region;
         end if;
         Next := Strict_Ada.Record_Parent (Next);
      end loop;
      return null;
   end Discriminants_Region;

   function Discriminants_Of_Formal (Formal : Type_Decl.Tree)
     return Lists.List is
   --  Return the same for a formal type; see Formal_Type in ada_strict.y
      Decls : Lists.List;
   begin
      if Tree_Ptr_Of (Formal.Type_Definition).all in Module.Tree then
         Decls := Module.Tree
           (Tree_Ptr_Of (Formal.Type_Definition).all).Module_Exports;
         for I in 1 .. Lists.Length (Decls) loop
            if Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all in
              Operation.Tree
              and then Subtree_Image (Operation.Tree (Tree_Ptr_Of
                (Lists.Nth_Element (Decls, I)).all).Name) =
                  Subtree_Image (Formal.Name) & "@Constrain"
            then
               return Operation.Tree (Tree_Ptr_Of
                 (Lists.Nth_Element (Decls, I)).all).Operation_Inputs;
            end if;
         end loop;
      end if;
      return Lists.Empty_List;
   end Discriminants_Of_Formal;

   function Is_Descendant (Actual, Ancestor : Sym_Ptr; Place : Region_Ptr)
     return Boolean is
   --  Return True unless it is certain that the type of Actual, as it is
   --  visible at Place, is not a descendant of the type of Ancestor
      Next : Sym_Ptr := Actual;
      From : Region_Ptr := Place;
      Partial, Parent : Optional_Tree;
   begin
      for I in 1 .. Max_Chain loop
         if Next = null then
            return False;
         elsif Next.Enclosing_Region = null
           or else Strict_Ada.Have_Same_Type (Next, Ancestor)
         then
            return True;
         elsif not Is_Strict_Ada_Region (Next.Enclosing_Region) then
            return False;
         elsif Is_Null (Declaration (Next)) then
            return True;
         end if;
         Partial := Partial_Module (Next, From);
         if Type_Decl.Tree (Tree_Ptr_Of (Next.Definition).all).Is_New_Type
         then
            From := Next.Enclosing_Region;
         end if;
         if Not_Null (Partial) then
            Parent := Module.Tree (Tree_Ptr_Of (Partial).all)
              .Extends_Interface;
            if Is_Null (Parent) then
               return False;
            elsif Tree_Ptr_Of (Parent).all in Param_Decl.Tree then
               Parent := Param_Decl.Tree
                 (Tree_Ptr_Of (Parent).all).Param_Type;
            end if;
            Next := Strict_Ada.Type_Symbol (Parent, From);
            if Next = null then
               return True;
            end if;
         elsif Strict_Ada.Is_Class_Wide_Subtype (Next)
           and then Strict_Ada.Parent (Next) = null
         then
            --  The specific type is not known
            return True;
         else
            Next := Strict_Ada.Record_Parent (Next);
         end if;
      end loop;
      return True;
   end Is_Descendant;

   function Place_Of (From : Region_Ptr) return Region_Ptr is
     (if From.Lookup_Parent = null
        or else
          (From.Associated_Symbol /= null
           and then Ada.Strings.Fixed.Tail
             (Sym_Name (From.Associated_Symbol), 7) = "@Sample")
      then From
      else From.Enclosing_Region);

   function Hides_Discriminants (Sym : Sym_Ptr; Place : Region_Ptr)
     return Boolean is
   --  Return True if the partial view of a type has no discriminants, but its
   --  full view has them
      Its_View : constant View := View_Of (Sym, Place);
   begin
      return Its_View.Class = A_Private_Type
        and then Not_Null (Partial_Module (Its_View.Sym, Place))
        and then not Has_Unknown_Discriminants (Sym, Place)
        and then Strict_Ada.Has_Discriminants (Its_View.Sym)
        and then Module.Tree (Tree_Ptr_Of (Its_View.Unit).all).Category not in
          Module.Extension .. Module.Synchronized_Private_Extension
        and then not
          (for some I in 1 .. Lists.Length (Module.Tree
             (Tree_Ptr_Of (Its_View.Unit).all).Module_Exports) =>
               Tree_Ptr_Of (Lists.Nth_Element (Module.Tree
                 (Tree_Ptr_Of (Its_View.Unit).all).Module_Exports, I)).all
                   in Obj_Decl.Tree);
   end Hides_Discriminants;

   function Is_Certainly_Outside (Sym, Ancestor : Sym_Ptr) return Boolean is
   --  Return True if the subtype Sym certainly has values that are not in
   --  the subtype Ancestor, RM 4.9.1 (4/5)
      Values : constant Strict_Ada.Static_Subtype :=
        Strict_Ada.Static_Values (Sym);
      Allowed : constant Strict_Ada.Static_Subtype :=
        Strict_Ada.Static_Values (Ancestor);
      use type Strict_Ada.Static_Integer;
   begin
      return Values.Is_Known and then Allowed.Is_Known
        and then not
          (for all V of Values.Values =>
             (for some A of Allowed.Values =>
                V.Low >= A.Low and then V.High <= A.High));
   end Is_Certainly_Outside;

   function Has_Range (Bounds : Strict_Ada.Static_Subtype; Sym : Sym_Ptr)
     return Boolean is
   --  Return True unless it is certain that subtype Sym has other bounds
      Values : constant Strict_Ada.Static_Subtype :=
        Strict_Ada.Static_Values (Sym);
      use type Strict_Ada.Value_Set;
   begin
      return not Bounds.Is_Known or else not Values.Is_Known
        or else Bounds.Values = Values.Values;
   end Has_Range;

   function Unmarked (Mark : Optional_Tree) return String is
   --  Return the name of a subtype for a message
      Name : constant String := Subtree_Image (Mark);
   begin
      return
        (if Name'Length > 0 and then Name (Name'First) = '!'
         then Name (Name'First + 1 .. Name'Last) else Name);
   end Unmarked;

   procedure Check_Discriminants
     (T : Type_Decl.Tree; Formal : Type_Decl.Tree; Sym : Sym_Ptr;
      From, Place : Region_Ptr) is
   --  The formal type has discriminants, RM 12.5.1 (11/3 - 14)
      Wanted : constant Lists.List := Discriminants_Of_Formal (Formal);
      Given  : constant Lists.List := Discriminants_Of (Sym);
      Its_Region : constant Region_Ptr := Discriminants_Region (Sym);
   begin
      if Has_Unknown_Discriminants (Sym, Place)
        or else Lists.Length (Wanted) /= Lists.Length (Given)
        or else Hides_Discriminants (Sym, Place)
      then
         Sem_Error
           (T.Type_Definition, What (T) & " must have"
            & Natural'Image (Lists.Length (Wanted)) & " discriminant"
            & (if Lists.Length (Wanted) = 1 then "" else "s"));
         return;
      elsif Strict_Ada.Is_Constrained (Sym) then
         Sem_Error
           (T.Type_Definition, What (T) & " cannot be constrained");
         return;
      end if;
      for I in 1 .. Lists.Length (Wanted) loop
         if not Interface_Rules.Are_Matching_Subtypes
           (Strict_Ada.Param_Type (Lists.Nth_Element (Wanted, I)), From,
            Strict_Ada.Param_Type (Lists.Nth_Element (Given, I)), Its_Region)
         then
            Sem_Error
              (T.Type_Definition, "discriminant "
               & Subtree_Image (Param_Decl.Tree (Tree_Ptr_Of
                   (Lists.Nth_Element (Given, I)).all).Name)
               & " of " & What (T) & " must be of subtype "
               & Subtree_Image (Strict_Ada.Param_Type
                   (Lists.Nth_Element (Wanted, I))));
            return;
         end if;
      end loop;
   end Check_Discriminants;

   function Is_Not_Null (Def : Optional_Tree) return Boolean is
     (Not_Null (Def) and then Tree_Ptr_Of (Def).all in Qualifier.Tree
      and then Qualifier.Tree (Tree_Ptr_Of (Def).all).Qualifiers
        (Qualifier.Is_Not_Null));

   function Excludes_Null (Sym : Sym_Ptr) return Boolean is
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Is_Null (Declaration (Next));
         if Is_Not_Null (Definition_Of (Next)) then
            return True;
         end if;
         Next := Strict_Ada.Parent (Next);
      end loop;
      return False;
   end Excludes_Null;

   function Is_Constrained_Array (Sym : Sym_Ptr) return Boolean is
     (Strict_Ada.Find (Sym, "First_1") /= null
      or else Strict_Ada.Find (Sym, "Constraint") /= null);
   --  The latter is for a constraint that is just the names of subtypes

   procedure Check_Derived
     (T : Type_Decl.Tree; Info : Type_Decl.Formal_Info; Sym : Sym_Ptr;
      Its_View : View; From, Place : Region_Ptr) is
   --  RM 12.5.1 (5.1/5 - 10)
      Ancestor : constant Sym_Ptr :=
        Strict_Ada.Type_Symbol (Info.Ancestor, From);
      Ancestor_View : View;
   begin
      if Ancestor = null then
         return;
      end if;
      Ancestor_View := View_Of (Ancestor, Place);
      if Ancestor_View.Class = Not_Known then
         return;
      elsif Ancestor_View.Class = An_Access
        and then Its_View.Class = An_Access
        and then Excludes_Null (Ancestor) /= Excludes_Null (Sym)
      then
         Sem_Error
           (T.Type_Definition, What (T)
            & (if Excludes_Null (Ancestor) then " must" else " cannot")
            & " exclude null, since " & Subtree_Image (Info.Ancestor)
            & (if Excludes_Null (Ancestor) then " does" else " does not"));
         return;
      elsif Info.Is_Tagged /= Is_Tagged (Its_View) then
         Sem_Error
           (T.Type_Definition, What (T) & " must be derived from "
            & Subtree_Image (Info.Ancestor) & " and "
            & (if Info.Is_Tagged then "tagged" else "not tagged"));
         return;
      elsif Ancestor_View.Class /= An_Interface
        --  Else see Interface_Rules
        and then not Is_Descendant (Sym, Ancestor, Place)
      then
         Sem_Error
           (T.Type_Definition, What (T) & " must be derived from "
            & Subtree_Image (Info.Ancestor));
         return;
      end if;
      if Ancestor_View.Class = An_Array then
         if Is_Constrained_Array (Ancestor) /=
           Is_Constrained_Array (Sym)
         then
            Sem_Error
              (T.Type_Definition, What (T)
               & (if Is_Constrained_Array (Ancestor)
                  then " must be constrained, since "
                  else " cannot be constrained, since ")
               & Subtree_Image (Info.Ancestor)
               & (if Is_Constrained_Array (Ancestor)
                  then " is" else " is not"));
         elsif Is_Constrained_Array (Ancestor)
           and then not Strict_Ada.Have_Same_Index_Ranges
             (Ancestor, Sym)
         then
            Sem_Error
              (T.Type_Definition, What (T) & " must have the bounds of "
               & Subtree_Image (Info.Ancestor));
         end if;
      elsif Strict_Ada.Has_Discriminants (Ancestor)
        and then not Info.Has_Unknown
        and then Its_View.Class /= Class_Wide
        and then not Has_Unknown_Discriminants (Ancestor, Place)
        and then not Hides_Discriminants (Ancestor, Place)
      then
         if not Strict_Ada.Is_Constrained (Ancestor) then
            if not Strict_Ada.Has_Discriminants (Sym)
              or else Strict_Ada.Is_Constrained (Sym)
            then
               Sem_Error
                 (T.Type_Definition, What (T)
                  & " cannot be constrained, since "
                  & Subtree_Image (Info.Ancestor) & " is not");
            elsif Lists.Length (Discriminants_Of (Sym)) /=
              Lists.Length (Discriminants_Of (Ancestor))
            then
               Sem_Error
                 (T.Type_Definition, What (T) & " must have the "
                  & "discriminants of " & Subtree_Image (Info.Ancestor));
            end if;
         elsif Strict_Ada.Has_Discriminants (Sym)
           and then not Strict_Ada.Is_Constrained (Sym)
         then
            Sem_Error
              (T.Type_Definition, What (T) & " must be constrained, since "
               & Subtree_Image (Info.Ancestor) & " is");
         end if;
      elsif Ancestor_View.Class in Discrete
        and then Is_Certainly_Outside (Sym, Ancestor)
      then
         Sem_Error
           (T.Type_Definition, What (T) & " has values that are not in "
            & Subtree_Image (Info.Ancestor));
      end if;
   end Check_Derived;

   ------------------ Array and access types ------------------

   function Declared_With (Formal : Type_Decl.Tree; Suffix : String)
     return Optional_Tree is
   --  Return the definition of the type T@Suffix, or of T itself if Suffix is
   --  empty, that the parser has made for the formal type T.  Return null if
   --  there is none.
      Decls : Lists.List;
      Name  : constant String := Subtree_Image (Formal.Name) & Suffix;
   begin
      if Tree_Ptr_Of (Formal.Type_Definition).all in Module.Tree then
         Decls := Module.Tree
           (Tree_Ptr_Of (Formal.Type_Definition).all).Module_Exports;
         for I in 1 .. Lists.Length (Decls) loop
            if Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all in
              Type_Decl.Tree
              and then Subtree_Image (Type_Decl.Tree (Tree_Ptr_Of
                (Lists.Nth_Element (Decls, I)).all).Name) = Name
            then
               return Type_Decl.Tree (Tree_Ptr_Of
                 (Lists.Nth_Element (Decls, I)).all).Type_Definition;
            end if;
         end loop;
      end if;
      return Null_Optional_Tree;
   end Declared_With;

   function Has_Constant (Formal : Type_Decl.Tree; Suffix : String)
     return Boolean is
   --  Return True if the parser has declared the constant T@Suffix
      Decls : constant Lists.List := Module.Tree
        (Tree_Ptr_Of (Formal.Type_Definition).all).Module_Exports;
   begin
      return
        (for some I in 1 .. Lists.Length (Decls) =>
           Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all in Obj_Decl.Tree
           and then Strings.To_String (Obj_Decl.Tree (Tree_Ptr_Of
             (Lists.Nth_Element (Decls, I)).all).Name.Str) =
               Subtree_Image (Formal.Name) & Suffix);
   end Has_Constant;

   function Renamed_Subtype (Sym : Sym_Ptr) return Sym_Ptr is
   --  If Sym is just another name of a subtype, then return the latter
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Is_Null (Declaration (Next))
           or else not Is_Strict_Ada_Region (Next.Enclosing_Region)
           or else Type_Decl.Tree
             (Tree_Ptr_Of (Next.Definition).all).Is_New_Type
           or else Strict_Ada.Hidden (Next, "First") /= null
           or else Strict_Ada.Hidden (Next, "First_1") /= null
           or else Strict_Ada.Hidden (Next, "Constraint") /= null
           or else Strict_Ada.Has_Predicate (Next)
           or else Strict_Ada.Parent (Next) = null;
         Next := Strict_Ada.Parent (Next);
      end loop;
      return Next;
   end Renamed_Subtype;

   type Constraint_Kind is (None, Kept, Not_Kept);

   function Constraint_Of (Sym : Sym_Ptr; Is_Extra : Boolean)
     return Constraint_Kind is
   --  Return what is known of the constraint of a composite subtype.
   --  Is_Extra is True if there is one that is not kept.
     (if Is_Extra then Not_Kept
      elsif
        (if Strict_Ada.Is_Array (Sym) then Is_Constrained_Array (Sym)
         else Strict_Ada.Is_Constrained (Sym))
      then Kept
      else None);

   function Match_Statically
     (Left, Right : Sym_Ptr;
      Left_Extra, Right_Extra : Boolean := False) return Boolean is
   --  Return True unless it is certain that two subtypes do not match
   --  statically, RM 4.9.1 (1/5, 2/3).  Left_Extra is True if Left has a
   --  constraint that is not kept.
      L : constant Sym_Ptr := Renamed_Subtype (Left);
      R : constant Sym_Ptr := Renamed_Subtype (Right);
   begin
      if L = null or else R = null then
         return True;
      elsif not Strict_Ada.Have_Same_Type (L, R)
        or else Is_Class_Wide (L) /= Is_Class_Wide (R)
      then
         return False;
      elsif Strict_Ada.Is_Array (L) or else Strict_Ada.Has_Discriminants (L)
      then
         declare
            On_Left  : constant Constraint_Kind :=
              Constraint_Of (L, Left_Extra);
            On_Right : constant Constraint_Kind :=
              Constraint_Of (R, Right_Extra);
         begin
            return (On_Left = None) = (On_Right = None)
              and then (On_Left /= None
                        or else Unconstrained.Same_Aspect (L, R))
              and then
                (On_Left /= Kept or else On_Right /= Kept
                 or else not Strict_Ada.Is_Array (L)
                 or else Strict_Ada.Have_Same_Index_Ranges (L, R));
         end;
      else
         return L = R or else Left_Extra or else Right_Extra
           or else Interface_Rules.Have_Same_Values (L, R);
      end if;
   end Match_Statically;

   function Is_Access_To_Constant (Def : Optional_Tree) return Boolean is
     (Ada.Strings.Fixed.Index
        (Subtree_Image (Invocation.Tree (Tree_Ptr_Of (Qualified_Name.Tree
           (Tree_Ptr_Of (Def).all).Prefix).all).Prefix),
         "Access_Constant_Values") > 0);
   --  Def is the definition of an access-to-object type; see Access_To in
   --  ada_strict.y

   function Marks_Match
     (Mark : Optional_Tree; From : Region_Ptr;
      Def : Optional_Tree; Def_From : Region_Ptr;
      Mark_Extra, Def_Extra : Boolean := False) return Boolean;
   --  Return True unless it is certain that the two subtypes, each named in
   --  its region, do not match statically.  They can be anonymous access
   --  types.  Mark_Extra is True if Mark had a constraint.

   function Designated_Match
     (Wanted : Optional_Tree; From : Region_Ptr;
      Given : Optional_Tree; Given_From : Region_Ptr) return Boolean is
   --  Compare the designated subtypes of the definitions of two
   --  access-to-object types
     (Marks_Match
        (Interface_Rules.Designated_Mark (Wanted), From,
         Interface_Rules.Designated_Mark (Given), Given_From,
         Qualified_Name.Tree (Tree_Ptr_Of (Wanted).all).Has_Constraint,
         Qualified_Name.Tree (Tree_Ptr_Of (Given).all).Has_Constraint));

   function Marks_Match
     (Mark : Optional_Tree; From : Region_Ptr;
      Def : Optional_Tree; Def_From : Region_Ptr;
      Mark_Extra, Def_Extra : Boolean := False) return Boolean is
      Left, Right : Optional_Tree;
   begin
      if Is_Null (Mark) or else Is_Null (Def) then
         return True;
      end if;
      Left  := Qualifier.Unqualified_Tree (Mark);
      Right := Qualifier.Unqualified_Tree (Def);
      if Tree_Ptr_Of (Left).all in Operation.Tree
        and then Tree_Ptr_Of (Right).all in Operation.Tree
      then
         --  Anonymous access-to-subprogram types
         return Is_Not_Null (Mark) = Is_Not_Null (Def)
           and then Are_Subtype_Conformant
             (Operation.Tree (Tree_Ptr_Of (Left).all), From,
              Operation.Tree (Tree_Ptr_Of (Right).all), Def_From);
      elsif Tree_Ptr_Of (Left).all in Operation.Tree
        or else Tree_Ptr_Of (Right).all in Operation.Tree
      then
         return True;
      elsif Not_Null (Interface_Rules.Designated_Mark (Left))
        or else Not_Null (Interface_Rules.Designated_Mark (Right))
      then
         return Not_Null (Interface_Rules.Designated_Mark (Left))
           and then Not_Null (Interface_Rules.Designated_Mark (Right))
           and then Is_Access_To_Constant (Left) =
             Is_Access_To_Constant (Right)
           and then Is_Not_Null (Mark) = Is_Not_Null (Def)
           and then Designated_Match (Left, From, Right, Def_From);
      end if;
      declare
         L : constant Sym_Ptr := Specific_Type (Mark, From);
         R : constant Sym_Ptr := Specific_Type (Def, Def_From);
         L_Class_Wide : constant Boolean := Denotes_Class_Wide (Mark, From);
         R_Class_Wide : constant Boolean := Denotes_Class_Wide (Def, Def_From);
      begin
         return
           (if L = null or else R = null then True
            elsif L_Class_Wide or else R_Class_Wide
            then L_Class_Wide = R_Class_Wide
              and then Strict_Ada.Have_Same_Type (L, R)
            else Match_Statically (L, R, Mark_Extra, Def_Extra)
              and then
                (Is_Not_Null (Mark) or else Excludes_Null (L)) =
                  (Is_Not_Null (Def) or else Excludes_Null (R)));
      end;
   end Marks_Match;

   function Are_Subtype_Conformant
     (Left : Operation.Tree; Left_From : Region_Ptr;
      Right : Operation.Tree; Right_From : Region_Ptr) return Boolean is
      function All_Match (Left, Right : Lists.List) return Boolean is
        (Lists.Length (Left) = Lists.Length (Right)
         and then
           (for all I in 1 .. Lists.Length (Left) =>
              Marks_Match
                (Strict_Ada.Param_Type (Lists.Nth_Element (Left, I)),
                 Left_From,
                 Strict_Ada.Param_Type (Lists.Nth_Element (Right, I)),
                 Right_From)
              and then Unconstrained.Params_Match
                (Lists.Nth_Element (Left, I), Left_From,
                 Lists.Nth_Element (Right, I), Right_From)));
   begin
      return All_Match (Left.Operation_Inputs, Right.Operation_Inputs)
        and then All_Match (Left.Operation_Outputs, Right.Operation_Outputs)
        and then
          (for all I in 1 .. Lists.Length (Left.Operation_Inputs) =>
             Interface_Rules.Have_Same_Mode
               (Lists.Nth_Element (Left.Operation_Inputs, I),
                Lists.Nth_Element (Right.Operation_Inputs, I)));
   end Are_Subtype_Conformant;

   procedure Check_Array
     (T, Formal : Type_Decl.Tree; Sym : Sym_Ptr; Its_View : View;
      From : Region_Ptr) is
   --  RM 12.5.3 (5 - 8)
      Is_Constrained : constant Boolean := Has_Constant (Formal, "@First_1");

      function Path (Dimension : Positive) return String is
        (if Dimension = 1 then "" else "@Row" & Path (Dimension - 1));
      --  The rows of a multidimensional array have types of their own

      function Is_Aliased (Def : Optional_Tree) return Boolean is
        (Not_Null (Def) and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
         and then Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Is_Aliased);

      Wanted, Given : Positive := 1;
      Mark  : Optional_Tree;
      Index, Comp : Sym_Ptr;
   begin
      while Not_Null (Declared_With (Formal, Path (Wanted + 1))) loop
         Wanted := Wanted + 1;
      end loop;
      while Strict_Ada.Find (Strict_Ada.Row_Type (Sym, Given), "Row") /= null
      loop
         Given := Given + 1;
      end loop;
      if Wanted /= Given then
         Sem_Error
           (T.Type_Definition, What (T) & " must have"
            & Natural'Image (Wanted) & " dimension"
            & (if Wanted = 1 then "" else "s"));
         return;
      elsif Is_Constrained /= Is_Constrained_Array (Sym) then
         Sem_Error
           (T.Type_Definition, What (T)
            & (if Is_Constrained
               then " must be constrained, since the formal type is"
               else " cannot be constrained, since the formal type is not"));
         return;
      elsif not Is_Constrained and then Unconstrained.Is_Flexible (Sym)
        and then not Has_Constant (Formal, "@Is_Constrained")
      then
         --  The generic body relies on this, RM 3.3 (23.12)
         Sem_Error
           (T.Type_Definition, "the aspect Constrained of " & What (T)
            & " cannot be False, since it is not specified for the formal "
            & "type (RM 12.5.3)");
         return;
      end if;
      for I in 1 .. Wanted loop
         Mark := Declared_With (Formal, Path (I) & "@Index_1");
         Index := Strict_Ada.Index_Subtype (Sym, I);
         if Not_Null (Mark) and then Index /= null
           and then Strict_Ada.Type_Symbol (Mark, From) /= null
           and then
             (if Is_Constrained
              then not Strict_Ada.Have_Same_Type
                  (Strict_Ada.Type_Symbol (Mark, From), Index)
                or else not Has_Range
                  (Strict_Ada.Index_Range (Sym, I),
                   Strict_Ada.Type_Symbol (Mark, From))
              else not Match_Statically
                (Strict_Ada.Type_Symbol (Mark, From), Index))
         then
            Sem_Error
              (T.Type_Definition, What (T) & " must have the index "
               & (if Is_Constrained then "range of " else "subtype ")
               & Unmarked (Mark)
               & (if Wanted = 1 then ""
                  else " for dimension" & Natural'Image (I)));
            return;
         end if;
      end loop;
      Mark := Declared_With (Formal, Path (Wanted) & "@Comp");
      Comp := Strict_Ada.Find (Strict_Ada.Row_Type (Sym, Wanted), "Comp");
      if Comp /= null and then Not_Null (Mark) then
         if (if Not_Null (Interface_Rules.Designated_Mark (Mark))
               or else Not_Null
                 (Interface_Rules.Designated_Mark (Definition_Of (Comp)))
               or else Denotes_Class_Wide (Mark, From)
             then not Marks_Match
               (Mark, From, Definition_Of (Comp), Comp.Enclosing_Region)
             else not Match_Statically
               (Strict_Ada.Type_Symbol (Mark, From), Comp))
         then
            Sem_Error
              (T.Type_Definition, "the components of " & What (T)
               & " must be of subtype " & Unmarked (Mark));
            return;
         end if;
      end if;
      if Is_Aliased (Declared_With (Formal, ""))
        and then Is_Strict_Ada_Region (Its_View.Sym.Enclosing_Region)
        and then not Is_Aliased (Definition_Of (Its_View.Sym))
      then
         Sem_Error
           (T.Type_Definition, What (T) & " must have aliased components");
      end if;
   end Check_Array;

   procedure Check_Access
     (T, Formal : Type_Decl.Tree; Sym : Sym_Ptr; Its_View : View;
      From : Region_Ptr) is
   --  RM 12.5.4 (3 - 5/3)
      Def : constant Optional_Tree := Declared_With (Formal, "");
      Wanted, Given : Optional_Tree;

      function Is_General (Def : Optional_Tree) return Boolean is
        (Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Is_Aliased);

      function Is_Protected (Op : Operation.Tree) return Boolean is
        (Op.Operation_Kind in Operation.Protected_Func_Type
           | Operation.Protected_Proc_Type);
   begin
      if Is_Null (Def) or else Is_Null (Definition_Of (Its_View.Sym)) then
         return;
      end if;
      Wanted := Qualifier.Unqualified_Tree (Def);
      Given  := Qualifier.Unqualified_Tree (Definition_Of (Its_View.Sym));
      if (Tree_Ptr_Of (Wanted).all in Operation.Tree) /=
        (Tree_Ptr_Of (Given).all in Operation.Tree)
      then
         Sem_Error
           (T.Type_Definition, What (T) & " must be an access-to-"
            & (if Tree_Ptr_Of (Wanted).all in Operation.Tree
               then "subprogram" else "object") & " type");
      elsif Is_Not_Null (Def) /= Excludes_Null (Sym) then
         Sem_Error
           (T.Type_Definition, What (T)
            & (if Is_Not_Null (Def)
               then " must exclude null, since the formal type does"
               else " cannot exclude null, since the formal type does not"));
      elsif Tree_Ptr_Of (Wanted).all in Operation.Tree then
         declare
            Left  : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Wanted).all);
            Right : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Given).all);
         begin
            if Is_Protected (Left) /= Is_Protected (Right) then
               Sem_Error
                 (T.Type_Definition, What (T)
                  & (if Is_Protected (Left) then " must" else " cannot")
                  & " be an access-to-protected-subprogram type");
            elsif not Are_Subtype_Conformant
              (Left, From, Right, Its_View.Sym.Enclosing_Region)
            then
               Sem_Error
                 (T.Type_Definition, What (T)
                  & " must have the profile of the formal type");
            end if;
         end;
      elsif Is_Access_To_Constant (Wanted) /= Is_Access_To_Constant (Given)
      then
         Sem_Error
           (T.Type_Definition, What (T)
            & (if Is_Access_To_Constant (Wanted) then " must be"
               else " cannot be")
            & " an access-to-constant type");
      elsif Is_General (Wanted) and then not Is_General (Given) then
         Sem_Error
           (T.Type_Definition, What (T)
            & " must be a general access type (access all)");
      elsif not Designated_Match
        (Wanted, From, Given, Its_View.Sym.Enclosing_Region)
      then
         Sem_Error
           (T.Type_Definition, What (T) & " must designate subtype "
            & Unmarked (Interface_Rules.Designated_Mark (Wanted)));
      end if;
   end Check_Access;

   procedure Check_Match
     (T : Type_Decl.Tree; From : Region_Ptr; Is_Limited : Boolean) is
      Mark  : Optional_Tree;
      Sym   : Sym_Ptr;
      Place : Region_Ptr;
      Info  : Type_Decl.Formal_Info;
      Its_View : View;

      procedure Report (Kind : String) is
      begin
         Sem_Error
           (T.Type_Definition, What (T) & " must be " & Kind
            & (if Its_View.Class = A_Private_Type
               then ", but that is private" else ""));
      end Report;
   begin
      if Is_Null (T.Formal) or else Is_Null (T.Type_Definition)
        or else Is_Checked_Before (T)
      then
         return;
      end if;
      Info := Type_Decl.Tree (Tree_Ptr_Of (T.Formal).all).Info;
      Mark := Qualifier.Unqualified_Tree (T.Type_Definition);
      Sym  := Strict_Ada.Type_Symbol (T.Type_Definition, From);
      if Sym = null then
         Sym := Strict_Ada.Type_Symbol (T.Name, From);
         --  For S'Class and S'Base
      end if;
      if Info.Class = Type_Decl.Not_Formal or else Sym = null then
         return;
      end if;
      Place := Place_Of (From);
      Its_View := View_Of (Sym, Place);
      if Is_Class_Wide_Mark (T.Type_Definition) then
         Its_View.Class := Class_Wide;
      end if;
      if Its_View.Class = Not_Known then
         return;
      elsif Its_View.Class = Incomplete
        and then Info.Class /= Type_Decl.Formal_Incomplete
      then
         Sem_Error
           (T.Type_Definition, What (T) & " cannot be an incomplete type");
         return;
      end if;

      case Info.Class is
         when Type_Decl.Not_Formal | Type_Decl.Formal_Interface =>
            return;

         when Type_Decl.Formal_Private | Type_Decl.Formal_Incomplete =>
            if Info.Is_Tagged and then not Is_Tagged (Its_View) then
               Sem_Error (T.Type_Definition, What (T) & " must be tagged");
               return;
            end if;

         when Type_Decl.Formal_Discrete =>
            if Its_View.Class not in Discrete then
               Report ("a discrete type");
            end if;
            return;

         when Type_Decl.Formal_Signed =>
            if Its_View.Class /= Signed then
               Report ("a signed integer type");
            end if;
            return;

         when Type_Decl.Formal_Modular =>
            if Its_View.Class /= Modular then
               Report ("a modular type");
            end if;
            return;

         when Type_Decl.Formal_Float =>
            if Its_View.Class /= Floating then
               Report ("a floating point type");
            end if;
            return;

         when Type_Decl.Formal_Fixed =>
            if Its_View.Class /= Ordinary_Fixed then
               Report ("an ordinary fixed point type");
            end if;
            return;

         when Type_Decl.Formal_Decimal =>
            if Its_View.Class /= Decimal then
               Report ("a decimal fixed point type");
            end if;
            return;

         when Type_Decl.Formal_Array =>
            if Its_View.Class /= An_Array then
               Report ("an array type");
            else
               Check_Array
                 (T, Type_Decl.Tree (Tree_Ptr_Of (T.Formal).all),
                  Sym, Its_View, From);
            end if;
            return;

         when Type_Decl.Formal_Access =>
            if Its_View.Class /= An_Access then
               Report ("an access type");
            else
               Check_Access
                 (T, Type_Decl.Tree (Tree_Ptr_Of (T.Formal).all),
                  Sym, Its_View, From);
            end if;
            return;

         when Type_Decl.Formal_Derived =>
            Check_Derived (T, Info, Sym, Its_View, From, Place);
      end case;

      --  A private, derived or incomplete type
      if not Lists.Is_Empty (Discriminants_Of_Formal
        (Type_Decl.Tree (Tree_Ptr_Of (T.Formal).all)))
      then
         Check_Discriminants
           (T, Type_Decl.Tree (Tree_Ptr_Of (T.Formal).all), Sym, From, Place);
      elsif Info.Class = Type_Decl.Formal_Private
        and then not Info.Has_Unknown
        and then
          (Its_View.Class = Class_Wide
           or else not Is_Definite (T.Type_Definition, Sym, From, Place))
      then
         Sem_Error
           (T.Type_Definition, What (T) & " must be definite, since "
            & Formal_Name (T) & " has no (<>)");
      end if;
      if Is_Limited and then not Info.Is_Limited
        and then
          (Info.Class = Type_Decl.Formal_Private
           or else
             (Info.Class = Type_Decl.Formal_Derived
              and then Info.Is_Tagged
              and then View_Of (Strict_Ada.Type_Symbol (Info.Ancestor, From),
                                Place).Class = An_Interface))
      then
         Sem_Error
           (T.Type_Definition, What (T) & " cannot be limited, since "
            & Formal_Name (T) & " is not");
      end if;
      Preelaboration.Check_Actual
        (T.Type_Definition, Info.Preelab, Sym, What (T), From, Place);
   end Check_Match;

end PSC.Trees.Semantics.Actual_Types;
