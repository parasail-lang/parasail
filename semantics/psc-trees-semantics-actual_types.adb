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
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Semantics.Interface_Rules;
with PSC.Trees.Semantics.Strict_Ada;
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

   function View_Of (Sym : Sym_Ptr; Place : Region_Ptr) return View is
   --  Return what is visible at Place of the type of the subtype Sym
      Next   : Sym_Ptr := Sym;
      From   : Region_Ptr := Place;
      Result : View;
   begin
      if Sym /= null and then Strict_Ada.Is_Class_Wide_Subtype (Sym) then
         return (Class_Wide, Sym, Null_Optional_Tree);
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
   --  Return True for "type T (<>) is private", for a formal type like that,
   --  and for one that is derived from it and has no discriminants of its own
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
     (Strict_Ada.Is_Definite (Mark, From)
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
            Parent := Type_Decl.Tree
              (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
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
         if (Strict_Ada.Find (Ancestor, "First_1") /= null) /=
           (Strict_Ada.Find (Sym, "First_1") /= null)
         then
            Sem_Error
              (T.Type_Definition, What (T)
               & (if Strict_Ada.Find (Ancestor, "First_1") /= null
                  then " must be constrained, since "
                  else " cannot be constrained, since ")
               & Subtree_Image (Info.Ancestor)
               & (if Strict_Ada.Find (Ancestor, "First_1") /= null
                  then " is" else " is not"));
         elsif Strict_Ada.Find (Ancestor, "First_1") /= null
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
      if Strict_Ada.Is_Class_Wide (Mark)
        or else
          (Tree_Ptr_Of (T.Type_Definition).all in Qualifier.Tree
           and then Qualifier.Tree (Tree_Ptr_Of (T.Type_Definition).all)
             .Qualifiers (Qualifier.Is_Polymorphic))
        --  See Bind in Instances
      then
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
            end if;
            return;

         when Type_Decl.Formal_Access =>
            if Its_View.Class /= An_Access then
               Report ("an access type");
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
   end Check_Match;

end PSC.Trees.Semantics.Actual_Types;
