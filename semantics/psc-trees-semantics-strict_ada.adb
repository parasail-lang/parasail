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

with PSC.Strings;
with PSC.Literal_Texts;
with PSC.Rationals;
with PSC.Univ_Integers;

with PSC.Trees.Assign_Stmt;
with PSC.Ada_Aspects;
with PSC.Ada_Issues;
with PSC.Trees.Annotation;
with PSC.Trees.Block_Stmt;
with PSC.Trees.Case_Construct;
with PSC.Trees.While_Stmt;
with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Vectors;
with Ada.Containers.Hashed_Maps;
with Ada.Strings.Hash;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with PSC.Trees.Binary;
with PSC.Trees.For_Loop_Construct;
with PSC.Trees.Iterator;
with PSC.Trees.Module;
with PSC.Trees.Semantics.Enum_Codes;
with PSC.Trees.Semantics.Globals;
with PSC.Trees.Semantics.Instances;
with PSC.Trees.Semantics.Iterator_Views;
with PSC.Trees.Semantics.Static;
with PSC.Trees.Block_Stmt;
with PSC.Trees.Conditional;
with PSC.Trees.Control_Stmt;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
with PSC.Trees.Property;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Type_Decl;
with PSC.Trees.Unary;
with PSC.Trees.Semantics.Info; use PSC.Trees.Semantics.Info;
with PSC.Trees.Semantics.Stable_Properties;
with PSC.Trees.Semantics.Static_Functions;
with PSC.Trees.Semantics.Preelaboration;
with PSC.Trees.Semantics.Slice_Views;
with PSC.Trees.Semantics.Unconstrained;
package body PSC.Trees.Semantics.Strict_Ada is

   use PSC.Symbols;
   use type Binary.Binary_Operator_Enum;
   use type Invocation.Invocation_Kind_Enum;

   Max_Chain : constant := 100;
   --  Limit on the length of a chain of subtypes, in case of an error

   function Id (Name : String; Pos : Position) return Optional_Tree is
     (Identifier.Make (Name, Pos));

   function Dim_Suffix (Name : String; Dimension : Positive) return String is
      Img : constant String := Positive'Image (Dimension);
   begin
      return Name & "_" & Img (Img'First + 1 .. Img'Last);
   end Dim_Suffix;

   function Is_Interval (OT : Optional_Tree) return Boolean is
     (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Binary.Tree
      and then Binary.Tree (Tree_Ptr_Of (OT).all).Operator =
        Binary.Closed_Interval_Op
      and then Not_Null (Binary.Tree (Tree_Ptr_Of (OT).all).Left_Operand));

   function To_Lower (Item : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Is_Box (OT : Optional_Tree) return Boolean is
     (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Binary.Tree
      and then Binary.Tree (Tree_Ptr_Of (OT).all).Operator =
        Binary.Closed_Interval_Op
      and then Is_Null (Binary.Tree (Tree_Ptr_Of (OT).all).Left_Operand));

   function Standard_True (Pos : Position) return Optional_Tree is
   --  Return Standard.Boolean'(#True).  An enclosing operator like "not"
   --  might not determine the type.
     (Qualified
        (Selection.Make
           (Prefix => Id ("Standard", Pos), Selector => Id ("Boolean", Pos)),
         Id ("#True", Pos), Pos));

   function Is_Comprehension (OT : Optional_Tree) return Boolean is
   --  Return True for "for I in S => Value" in an aggregate
     (Tree_Ptr_Of (OT).all in For_Loop_Construct.Tree
      and then For_Loop_Construct."="
        (For_Loop_Construct.Tree (Tree_Ptr_Of (OT).all).Kind,
         For_Loop_Construct.Container_Comprehension));

   function Is_Bracketed_Delta (Operands : Lists.List) return Boolean is
   --  Return True for the operands of [X with delta ...]
     (not Lists.Is_Empty (Operands)
      and then Not_Null (Lists.Nth_Element (Operands, 1))
      and then Tree_Ptr_Of (Lists.Nth_Element (Operands, 1)).all in
        Reference.Tree
      and then Subtree_Image (Reference.Tree (Tree_Ptr_Of
        (Lists.Nth_Element (Operands, 1)).all).Key) = "@Delta");

   function Has_Iterated_Component (Operands : Lists.List) return Boolean is
     (for some I in 1 .. Lists.Length (Operands) =>
        Not_Null (Lists.Nth_Element (Operands, I))
        and then Is_Comprehension (Lists.Nth_Element (Operands, I)));

   function Is_Declare_Expr (OT : Optional_Tree) return Boolean is
     (Not_Null (OT)
      and then Tree_Ptr_Of (OT).all in For_Loop_Construct.Tree
      and then For_Loop_Construct."="
        (For_Loop_Construct.Tree (Tree_Ptr_Of (OT).all).Kind,
         For_Loop_Construct.Declare_Expr));

   function Is_Aggregate (OT : Optional_Tree) return Boolean is
   begin
      if Is_Null (OT) or else Tree_Ptr_Of (OT).all not in Invocation.Tree then
         return False;
      end if;
      declare
         T : Invocation.Tree renames Invocation.Tree (Tree_Ptr_Of (OT).all);
      begin
         return T.Kind = Invocation.Class_Aggregate
           and then
             (Lists.Length (T.Operands) /= 1
              or else Tree_Ptr_Of (Lists.Nth_Element (T.Operands, 1)).all
                in Reference.Tree
              or else Is_Comprehension (Lists.Nth_Element (T.Operands, 1)));
      end;
   end Is_Aggregate;

   function Is_Expanded_Name (Name : Optional_Tree) return Boolean is
   --  Return True if Name has only identifiers in it
     (Not_Null (Name)
        and then
          (Tree_Ptr_Of (Name).all in Identifier.Tree
           or else (Tree_Ptr_Of (Name).all in Selection.Tree
                    and then Is_Expanded_Name
                      (Selection.Tree (Tree_Ptr_Of (Name).all).Prefix))
           or else (Tree_Ptr_Of (Name).all in Qualified_Name.Tree
                    and then Is_Expanded_Name
                      (Qualified_Name.Tree
                         (Tree_Ptr_Of (Name).all).Prefix))));

   function Name_Symbol (Name : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Return the symbol that Name denotes in region From, preferring a type.
   --  Return null if not found, or if Name selects from an object.
      Result, Prefix_Sym : Sym_Ptr;

      function Prefer_Type (Sym : Sym_Ptr) return Sym_Ptr is
      --  If Sym is a module, then return the type with the same name that is
      --  declared next to it (as for a record type) or in it (as for
      --  A2X.Core.Integer), if any
         Next : Sym_Ptr := Sym;
      begin
         if Sym = null or else Sym.Kind /= Module_Sym_Kind then
            return Sym;
         end if;
         while Next /= null and then Next.Kind /= Type_Sym_Kind loop
            Next := Next_Homonym_In_Region (Next);
         end loop;
         if Next = null then
            Next := Lookup_In_Region (Sym.Nested_Region, Sym.Str);
         end if;
         return
           (if Next /= null and then Next.Kind = Type_Sym_Kind then Next
            else Sym);
      end Prefer_Type;

      function Select_From_Enclosing
        (Prefix, Selector : Strings.U_String) return Sym_Ptr is
      --  If Prefix is the name of an enclosing subprogram, block or loop, then
      --  return what Selector denotes there, else null.
      --  See Selection_Action in psc-trees-semantics-static.adb.
         Region : Region_Ptr := From;
         Sym : Sym_Ptr;
      begin
         while Region /= null loop
            Sym := Lookup_In_Region (Region, Prefix);
            exit when Sym /= null
              and then Sym.Kind in Object_Sym_Kind | Param_Sym_Kind
                | Loop_Param_Sym_Kind;
            --  An object hides the unit of the same name
            Sym := Region.Associated_Symbol;
            if Sym /= null
              and then Sym.Kind in Operation_Sym_Kind | Statement_Sym_Kind
              and then Strings."=" (Sym.Str, Prefix)
            then
               Sym := Lookup_In_Region (Region, Selector);
               if Sym /= null then
                  return Sym;
               end if;
            end if;
            Region := Region.Enclosing_Region;
         end loop;
         return null;
      end Select_From_Enclosing;

      function Select_From (Prefix, Selector : Optional_Tree)
        return Sym_Ptr is
      begin
         if Tree_Ptr_Of (Selector).all not in Identifier.Tree then
            return null;
         end if;
         if Tree_Ptr_Of (Prefix).all in Identifier.Tree
           and then Is_Strict_Ada_Region (From)
         then
            Result := Select_From_Enclosing
              (Identifier.Tree (Tree_Ptr_Of (Prefix).all).Str,
               Identifier.Tree (Tree_Ptr_Of (Selector).all).Str);
            if Result /= null then
               return Prefer_Type (Result);
            end if;
         end if;
         Prefix_Sym := Name_Symbol (Prefix, From);
         if Prefix_Sym = null and then Is_Expanded_Name (Prefix) then
            Prefix_Sym := Lookup_Standalone_Item
              (Library_Region, Prefix, Region_For_Imports => From);
         end if;
         if Prefix_Sym = null or else Prefix_Sym.Kind /= Module_Sym_Kind then
            return null;
         end if;
         Result := Lookup_In_Region
           (Prefix_Sym.Nested_Region,
            Identifier.Tree (Tree_Ptr_Of (Selector).all).Str);
         return Prefer_Type (Result);
      end Select_From;
   begin
      if Is_Null (Name) then
         return null;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      begin
         if T in Identifier.Tree then
            declare
               Former : constant Position := Set_Use_Position
                 (if Is_Strict_Ada_Region (From)
                    and then not Can_Refer_Ahead (From)
                  then Identifier.Tree (T).Source_Pos
                  else Source_Positions.Null_Source_Position);
            begin
               Result := Lookup_In_Region_Chain
                 (From, Identifier.Tree (T).Str);
               Use_Position := Former;
               Use_Clause_Position := Former;
            end;
            return Prefer_Type (Result);
         elsif T in Selection.Tree then
            return Select_From
              (Selection.Tree (T).Prefix, Selection.Tree (T).Selector);
         elsif T in Qualified_Name.Tree then
            return Select_From
              (Qualified_Name.Tree (T).Prefix, Qualified_Name.Tree (T).Id);
         else
            return null;
         end if;
      end;
   end Name_Symbol;

   function Is_Not_Null (Def : Optional_Tree) return Boolean is
   --  Return True for "not null T"
     (Not_Null (Def) and then Tree_Ptr_Of (Def).all in Qualifier.Tree
      and then Qualifier.Tree (Tree_Ptr_Of (Def).all).Qualifiers
        (Qualifier.Is_Not_Null));

   function Unqualified_Type (Name : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Like Type_Symbol, but ignore a null exclusion
      Result : constant Sym_Ptr :=
        (if Is_Null (Name) then null
         else Name_Symbol (Qualifier.Unqualified_Tree (Name), From));
   begin
      return
        (if Result /= null and then Result.Kind = Type_Sym_Kind then Result
         else null);
   end Unqualified_Type;

   type Null_Exclusion is record
      Of_Type, Subtype_Sym : Sym_Ptr;
   end record;
   package Null_Exclusions is new Ada.Containers.Vectors
     (Positive, Null_Exclusion);
   Exclusions : Null_Exclusions.Vector;

   function With_Null_Exclusion (Sym : Sym_Ptr) return Sym_Ptr is
   --  Return the symbol of the anonymous subtype "not null Sym".  It is the
   --  same each time.  It has the name of Sym and is not in any region.
      Result : Sym_Ptr;
   begin
      for E of Exclusions loop
         if E.Of_Type = Sym then
            return E.Subtype_Sym;
         end if;
      end loop;
      Result := new Symbols.Symbol'(Sym.all);
      Result.Definition := Type_Decl.Make
        (Name => Identifier.Make (Sym.Str, Sym.Source_Pos),
         Is_New_Type => False,
         Type_Definition => Qualifier.Qualify
           (Qualifiers => (Qualifier.Is_Not_Null => True, others => False),
            Operand => Identifier.Make
              (Sym.Str, Source_Positions.Null_Source_Position)));
      Exclusions.Append ((Sym, Result));
      return Result;
   end With_Null_Exclusion;

   function Type_Symbol (Name : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
      Result : constant Sym_Ptr := Unqualified_Type (Name, From);
   begin
      return
        (if Result /= null and then Is_Not_Null (Name)
           and then Is_Strict_Ada_Region (Result.Enclosing_Region)
         then With_Null_Exclusion (Result)
         else Result);
   end Type_Symbol;

   function Object_Type_Symbol (Name : Optional_Tree) return Sym_Ptr is
      Sem : Sem_Ptr;
   begin
      if Is_Null (Name) or else Sem_Info (Name) = null
        or else Sem_Info (Name).all not in Semantic_Info'Class
      then
         return null;
      end if;
      Sem := Sem_Ptr (Sem_Info (Name));
      if Sem.Associated_Symbol /= null
        and then Not_Null (Sem.Associated_Symbol.Definition)
      then
         declare
            Def : Trees.Tree'Class renames
              Tree_Ptr_Of (Sem.Associated_Symbol.Definition).all;
         begin
            if Def in Obj_Decl.Tree then
               return Type_Symbol
                 (Obj_Decl.Tree (Def).Obj_Type,
                  Sem.Associated_Symbol.Enclosing_Region);
            elsif Def in Param_Decl.Tree then
               return Type_Symbol
                 (Param_Decl.Tree (Def).Param_Type,
                  Sem.Associated_Symbol.Enclosing_Region);
            end if;
         end;
      end if;
      return null;
   end Object_Type_Symbol;

   package Sym_Lists is new Ada.Containers.Vectors (Positive, Sym_Ptr);
   subtype Sym_List is Sym_Lists.Vector;

   function Hidden (Sym : Sym_Ptr; Suffix : String) return Sym_Ptr is
     (Lookup_In_Region
        (Sym.Enclosing_Region,
         Strings.String_Lookup (Sym_Name (Sym) & "@" & Suffix)));

   function Parent (Sym : Sym_Ptr) return Sym_Ptr is
   --  Return the symbol of the type that defines Sym, or null
   begin
      if Not_Null (Sym.Definition)
        and then Tree_Ptr_Of (Sym.Definition).all in Type_Decl.Tree
      then
         declare
            Result : constant Sym_Ptr := Unqualified_Type
              (Type_Decl.Tree
                 (Tree_Ptr_Of (Sym.Definition).all).Type_Definition,
               Sym.Enclosing_Region);
         begin
            return (if Result = Sym then null else Result);
         end;
      end if;
      return null;
   end Parent;

   function Excludes_Null (Sym : Sym_Ptr) return Boolean is
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Type_Decl.Tree;
         if Is_Not_Null (Type_Decl.Tree
           (Tree_Ptr_Of (Next.Definition).all).Type_Definition)
         then
            return True;
         end if;
         Next := Parent (Next);
      end loop;
      return False;
   end Excludes_Null;

   function Declared_Type (Sym : Sym_Ptr) return Sym_Ptr is
      Result : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Result = null or else Result.Kind /= Type_Sym_Kind
           or else Result.Enclosing_Region = null
           or else not Is_Strict_Ada_Region (Result.Enclosing_Region)
           or else Is_Null (Result.Definition)
           or else Tree_Ptr_Of (Result.Definition).all not in Type_Decl.Tree
           or else Type_Decl.Tree
             (Tree_Ptr_Of (Result.Definition).all).Is_New_Type
           or else Parent (Result) = null;
         Result := Parent (Result);
      end loop;
      return Result;
   end Declared_Type;

   Base_Suffix : constant String := "@Base";

   function Is_Base_Subtype (Sym : Sym_Ptr) return Boolean is
      Name : constant String := Sym_Name (Sym);
   begin
      return Name'Length > Base_Suffix'Length
        and then Name (Name'Last - Base_Suffix'Length + 1 .. Name'Last)
                   = Base_Suffix;
   end Is_Base_Subtype;

   function Base_Subtype (Sym : Sym_Ptr) return Sym_Ptr is
      Its_Type : constant Sym_Ptr := Declared_Type (Sym);
      Result : Sym_Ptr := null;
   begin
      if Its_Type /= null and then Its_Type.Enclosing_Region /= null then
         Result := Lookup_Declared
           (Its_Type.Enclosing_Region,
            Strings.String_Lookup (Sym_Name (Its_Type) & Base_Suffix));
         if Result = null and then Sym_Name (Its_Type) in "Natural" | "Positive"
         then
            --  Subtypes that are declared in Standard, which is not strict
            --  Ada
            Result := Lookup_Declared
              (Its_Type.Enclosing_Region, Strings.String_Lookup ("Integer"));
         end if;
      end if;
      return (if Result = null then Its_Type else Result);
   end Base_Subtype;

   function Array_Actual (Sym : Sym_Ptr; Suffix : String) return Sym_Ptr is
   --  If Sym is declared directly as an instance of Array_Types then return
   --  the symbol of its component or index subtype.  This is for a type
   --  declared in the dialect, like Standard.String, and for a formal array
   --  type, neither of which has hidden declarations.
      Def : Optional_Tree;
   begin
      if Is_Null (Sym.Definition)
        or else Tree_Ptr_Of (Sym.Definition).all not in Type_Decl.Tree
      then
         return null;
      end if;
      Def := Type_Decl.Tree
        (Tree_Ptr_Of (Sym.Definition).all).Type_Definition;
      if Is_Null (Def)
        or else Tree_Ptr_Of (Def).all not in Qualified_Name.Tree
      then
         return null;
      end if;
      declare
         Name : Qualified_Name.Tree renames
           Qualified_Name.Tree (Tree_Ptr_Of (Def).all);
         Actuals : Lists.List;
      begin
         if Tree_Ptr_Of (Name.Id).all not in Identifier.Tree
           or else Strings.To_String
             (Identifier.Tree (Tree_Ptr_Of (Name.Id).all).Str) /= "Array_Type"
           or else Tree_Ptr_Of (Name.Prefix).all not in Invocation.Tree
         then
            return null;
         end if;
         Actuals := Invocation.Tree
           (Tree_Ptr_Of (Name.Prefix).all).Operands;
         return
           (if Lists.Length (Actuals) /= 2 then null
            else Type_Symbol
              (Lists.Nth_Element
                 (Actuals, (if Suffix = "Comp" then 1 else 2)),
               Sym.Enclosing_Region));
      end;
   end Array_Actual;

   function Find (Sym : Sym_Ptr; Suffix : String) return Sym_Ptr is
      Next : Sym_Ptr := Sym;
      Result : Sym_Ptr;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Suffix in "First" | "Last" and then Is_Base_Subtype (Next) then
            --  It has no constraint
            return null;
         end if;
         Result := Hidden (Next, Suffix);
         if Result = null and then Suffix in "Comp" | "Index_1" then
            Result := Array_Actual (Next, Suffix);
         end if;
         if Result /= null then
            return Result;
         end if;
         Next := Parent (Next);
      end loop;
      return null;
   end Find;

   function Is_Array (Sym : Sym_Ptr) return Boolean is
     (Find (Sym, "Index_1") /= null);

   function Modulus_Of (Sym : Sym_Ptr) return Optional_Tree;
   --  Return M if Sym is declared by "type T is mod M", else null

   function Has_Numeric_Range (Sym : Sym_Ptr) return Boolean;

   function Is_Scalar (Sym : Sym_Ptr) return Boolean is
      Next : Sym_Ptr := Sym;
   begin
      if Find (Sym, "First") /= null
        or else not Lists.Is_Empty (Literals_Of (Sym))
        or else Has_Numeric_Range (Sym)
      then
         return True;
      end if;
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if not Is_Strict_Ada_Region (Next.Enclosing_Region)
           and then Sym_Name (Next) in
             "Integer" | "Natural" | "Positive" | "Long_Integer"
               | "Short_Integer" | "Long_Long_Integer" | "Float"
               | "Long_Float" | "Short_Float" | "Boolean" | "Character"
               | "Wide_Character" | "Wide_Wide_Character" | "Duration"
         then
            return True;  --  Package Standard is not in strict Ada
         end if;
         if Not_Null (Modulus_Of (Next)) then
            return True;
         end if;
         Next := Parent (Next);
      end loop;
      return False;
   end Is_Scalar;

   function Row_Type
     (Sym : Sym_Ptr; Dimension : Positive) return Sym_Ptr is
      Result : Sym_Ptr := Sym;
   begin
      for I in 2 .. Dimension loop
         exit when Find (Result, "Row") = null;
         Result := Find (Result, "Row");
      end loop;
      return Result;
   end Row_Type;

   function Enumeration_Root (Sym : Sym_Ptr) return Sym_Ptr is
      Result : Sym_Ptr := Sym;
      Next   : Sym_Ptr := Sym;
      Is_Enumeration : constant Boolean := Sym /= null
        and then not Lists.Is_Empty (Literals_Of (Sym));
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if not Is_Strict_Ada_Region (Next.Enclosing_Region) then
            if Sym_Name (Next) in "Boolean" | "Character"
              | "Wide_Character" | "Wide_Wide_Character"
            then
               return Next;
            end if;
            exit;
         end if;
         Result := Next;
         Next := Parent (Next);
      end loop;
      return (if Is_Enumeration then Result else null);
   end Enumeration_Root;

   function Are_Convertible_Arrays (Left, Right : Sym_Ptr) return Boolean is
      Left_Row, Right_Row, Left_Comp, Right_Comp : Sym_Ptr;
   begin
      for I in 1 .. 100 loop
         Left_Row := Row_Type (Left, I);
         Right_Row := Row_Type (Right, I);
         if Enumeration_Root (Find (Left_Row, "Index_1")) /=
           Enumeration_Root (Find (Right_Row, "Index_1"))
         then
            return False;
         elsif (Find (Left_Row, "Row") = null) /=
           (Find (Right_Row, "Row") = null)
         then
            return False;
         end if;
         exit when Find (Left_Row, "Row") = null;
      end loop;
      Left_Comp := Find (Left_Row, "Comp");
      Right_Comp := Find (Right_Row, "Comp");
      return Left_Comp = null or else Right_Comp = null
        or else Declared_Type (Left_Comp) = Declared_Type (Right_Comp);
   end Are_Convertible_Arrays;

   function Reference_To
     (Sym : Sym_Ptr; From : Region_Ptr; Pos : Position)
      return Optional_Tree is

      Found : Sym_Ptr;
   begin
      if Region_Encloses_Region
        (Encloser => Sym.Enclosing_Region, Enclosed => From)
      then
         Found := Lookup_In_Region_Chain (From, Sym.Str);
         if Found /= null
           and then Found.Enclosing_Region.Syms = Sym.Enclosing_Region.Syms
         then
            return Identifier.Make (Sym.Str, Pos);
         end if;
      end if;
      --  It is not visible under its own name.
      return Identifier.Make (Direct_Name (Sym), Pos);
   end Reference_To;

   function Member
     (Sym : Sym_Ptr; Name : String; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
     (Qualified_Name.Make
        (Prefix => Reference_To (Sym, From, Pos), Id => Id (Name, Pos)));

   function Call
     (Func : Optional_Tree; Operands : Lists.List; Pos : Position)
      return Optional_Tree is
     (Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Func,
         Operands => Operands,
         Source_Pos => Pos));

   function Interval
     (Low, High : Optional_Tree; Pos : Position) return Optional_Tree is
     (Binary.Make
        (Operator => Binary.Closed_Interval_Op,
         Left_Operand => Low,
         Right_Operand => High,
         Source_Pos => Pos));

   function Standard_Bound
     (Sym : Sym_Ptr; Attribute : String; Pos : Position)
      return Optional_Tree is
   --  Standard is written in the dialect, so it has no hidden constants.
   --  Return the bound of Natural and Positive.
      Next : Sym_Ptr := Sym;
   begin
      if Attribute = "First" then
         for I in 1 .. Max_Chain loop
            exit when Next = null or else Next.Enclosing_Region = null;
            if Hidden (Next, "First") /= null then
               exit;
            elsif Next.Enclosing_Region.Associated_Symbol /= null
              and then
                Sym_Name (Next.Enclosing_Region.Associated_Symbol) =
                  "Standard"
              and then (Sym_Name (Next) = "Positive"
                        or else Sym_Name (Next) = "Natural")
            then
               return Qualified
                 (Selection.Make
                    (Prefix => Id ("Standard", Pos),
                     Selector => Id ("Integer", Pos)),
                  Id ((if Sym_Name (Next) = "Positive" then "1" else "0"),
                      Pos),
                  Pos);
            end if;
            Next := Parent (Next);
         end loop;
      end if;
      return Null_Optional_Tree;
   end Standard_Bound;

   function Bound
     (Sym : Sym_Ptr; Attribute : String; Dimension : Natural;
      From : Region_Ptr; Pos : Position) return Optional_Tree is
      Result : Sym_Ptr;
   begin
      if Sym = null then
         return Null_Optional_Tree;
      elsif Dimension = 0 then
         declare
            Value : Optional_Tree := Standard_Bound (Sym, Attribute, Pos);
         begin
            if Is_Null (Value) and then Find (Sym, Attribute) /= null then
               Value := Reference_To (Find (Sym, Attribute), From, Pos);
            end if;
            return
              (if Is_Null (Value)
                 or else not Crosses_New_Type (Sym, Attribute)
               then Value
               elsif Tree_Ptr_Of (Value).all in Invocation.Tree
               then Call  --  A literal, see Standard_Bound
                 (Member (Sym, """from_univ""", From, Pos),
                  Invocation.Tree (Tree_Ptr_Of (Value).all).Operands, Pos)
               --  The constant is of the parent type.  The conversion is not
               --  checked, see Is_Name_Of_Bound.
               else Call (Reference_To (Sym, From, Pos),
                          Lists.Make ((1 => Value)), Pos));
         end;
      else
         Result := Find (Sym, Dim_Suffix (Attribute, Dimension));
         if Result = null and then Find (Sym, "Constraint") /= null then
            --  The constraint had subtype marks in it, so this is an array
            --  with the right bounds
            declare
               Img : constant String := Positive'Image (Dimension);
            begin
               return Call
                 (Property.Make
                    (Operand => Reference_To
                       (Find (Sym, "Constraint"), From, Pos),
                     Property_Id => Id ("@" & Attribute, Pos),
                     Source_Pos => Pos),
                  Lists.Make ((1 => Id (Img (Img'First + 1 .. Img'Last),
                                        Pos))), Pos);
            end;
         elsif Result = null and then Dimension > 1 then
            --  See whether it is in the type of a row
            declare
               Comp : constant Sym_Ptr := Find (Sym, "Comp");
            begin
               return
                 (if Comp = null then Null_Optional_Tree
                  else Bound (Comp, Attribute, Dimension - 1, From, Pos));
            end;
         end if;
      end if;
      return
        (if Result = null then Null_Optional_Tree
         else Reference_To (Result, From, Pos));
   end Bound;

   function Bound_Or_Base
     (Sym : Sym_Ptr; Attribute : String; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
      Result : constant Optional_Tree := Bound (Sym, Attribute, 0, From, Pos);
   begin
      if Not_Null (Result) then
         return Result;
      end if;
      return Call
        (Member (Sym, "@" & Attribute, From, Pos), Lists.Empty_List, Pos);
   end Bound_Or_Base;

   function Crosses_New_Type (Sym : Sym_Ptr; Suffix : String)
     return Boolean is
   --  Return True if a derived type comes between Sym and the type that
   --  declares Sym@Suffix
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null
           or else Hidden (Next, Suffix) /= null;
         if Not_Null (Next.Definition)
           and then Tree_Ptr_Of (Next.Definition).all in Type_Decl.Tree
           and then Type_Decl.Tree
             (Tree_Ptr_Of (Next.Definition).all).Is_New_Type
         then
            return True;
         end if;
         Next := Parent (Next);
      end loop;
      return False;
   end Crosses_New_Type;

   function Is_Evaluated_Once
     (OT : Optional_Tree; From : Region_Ptr) return Boolean is
   --  Return False if evaluating the expression again might create another
   --  object, or give another value, because it has a function call or an
   --  allocator
      function Is_Literal (Func_Body : Optional_Tree) return Boolean is
      --  Return True for (#Red), the body of an enumeration literal
        (Not_Null (Func_Body)
         and then Tree_Ptr_Of (Func_Body).all in Invocation.Tree
         and then Invocation."="
           (Invocation.Tree (Tree_Ptr_Of (Func_Body).all).Kind,
            Invocation.Class_Aggregate)
         and then Lists.Length
           (Invocation.Tree (Tree_Ptr_Of (Func_Body).all).Operands) = 1
         and then Tree_Ptr_Of (Lists.Nth_Element
           (Invocation.Tree (Tree_Ptr_Of (Func_Body).all).Operands, 1)).all in
             Identifier.Tree
         and then Strings.To_String (Identifier.Tree (Tree_Ptr_Of
           (Lists.Nth_Element (Invocation.Tree
              (Tree_Ptr_Of (Func_Body).all).Operands, 1)).all).Str) (1) = '#');

      function Is_Function (Name : Optional_Tree) return Boolean is
         Sym : constant Sym_Ptr := Name_Symbol (Name, From);
      begin
         return Sym /= null and then Sym.Kind = Operation_Sym_Kind
           and then Tree_Ptr_Of (Sym.Definition).all in Operation.Tree
           and then not Is_Literal
             (Operation.Tree (Tree_Ptr_Of (Sym.Definition).all).Statements);
      end Is_Function;
   begin
      if Is_Null (OT) then
         return True;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Identifier.Tree then
            return not Is_Function (OT);
         elsif T in Selection.Tree then
            return not Is_Function (OT)
              and then Is_Evaluated_Once (Selection.Tree (T).Prefix, From);
         elsif T in Reference.Tree then
            return Is_Evaluated_Once (Reference.Tree (T).Referent, From);
         elsif T in Qualifier.Tree then
            return Is_Evaluated_Once (Qualifier.Tree (T).Operand, From);
         elsif T in Unary.Tree then
            return Is_Evaluated_Once (Unary.Tree (T).Operand, From);
         elsif T in Binary.Tree then
            return Is_Evaluated_Once (Binary.Tree (T).Left_Operand, From)
              and then Is_Evaluated_Once (Binary.Tree (T).Right_Operand, From);
         elsif T in Property.Tree then
            return Tree_Ptr_Of (Property.Tree (T).Property_Id).all not in
              Identifier.Tree
              or else Strings.To_String (Identifier.Tree
                (Tree_Ptr_Of (Property.Tree (T).Property_Id).all).Str) /=
                  "@Default";
         elsif T in Invocation.Tree then
            if Not_Null (Invocation.Tree (T).Prefix) then
               declare
                  Prefix : Trees.Tree'Class renames
                    Tree_Ptr_Of (Invocation.Tree (T).Prefix).all;
               begin
                  if (Prefix in Identifier.Tree
                      and then Strings.To_String
                        (Identifier.Tree (Prefix).Str) = """new_object""")
                    or else (Prefix in Qualified_Name.Tree
                      and then Tree_Ptr_Of
                        (Qualified_Name.Tree (Prefix).Id).all in
                          Identifier.Tree
                      and then Strings.To_String (Identifier.Tree
                        (Tree_Ptr_Of (Qualified_Name.Tree (Prefix).Id).all)
                          .Str) = """new_object""")
                    or else
                      (Prefix in Identifier.Tree | Selection.Tree
                       and then Is_Function (Invocation.Tree (T).Prefix))
                    or else
                      --  A new task or protected object, or a copy that
                      --  has been adjusted
                      (Prefix not in Identifier.Tree
                       and then
                         (Ada.Strings.Fixed.Index
                            (Subtree_Image (Invocation.Tree (T).Prefix),
                             "Tasking") > 0
                          or else Ada.Strings.Fixed.Index
                            (Subtree_Image (Invocation.Tree (T).Prefix),
                             "Controlled_Support") > 0))
                  then
                     return False;
                  end if;
               end;
            end if;
            for I in 1 .. Lists.Length (Invocation.Tree (T).Operands) loop
               if not Is_Evaluated_Once
                 (Lists.Nth_Element (Invocation.Tree (T).Operands, I), From)
               then
                  return False;
               end if;
            end loop;
            return True;
         else
            --  A lambda or a statement might have such calls inside
            return T not in Operation.Tree | Control_Stmt.Tree
              | Conditional.Tree | Block_Stmt.Tree | For_Loop_Construct.Tree;
         end if;
      end;
   end Is_Evaluated_Once;

   function Object_Of_Range
     (Low, High : Optional_Tree; From : Region_Ptr) return Optional_Tree;
   --  Return X if Low .. High is X'Range and X calls a function, else null

   function Rename_In_Declare
     (Name : String; Obj, Value : Optional_Tree; Pos : Position;
      Statement : Optional_Tree := Null_Optional_Tree) return Optional_Tree;
   --  Return (declare Name : ... renames Obj; [Statement] begin Value)

   function Bound_Of_Object
     (Bound : Optional_Tree; Pos : Position) return Optional_Tree;
   --  Return a copy of a bound of X'Range, with "@Prefix" instead of X

   function Fill
     (Sym : Sym_Ptr; Arr, First, Last, Value : Optional_Tree;
      From : Region_Ptr; Pos : Position; Index_Name : String := "@Index")
      return Optional_Tree is
   --  Return a call that returns Arr with components First .. Last replaced
   --  by Value, evaluated for each of them.  Sym is the array type.  Value
   --  can use Index_Name for the index.
     (if Not_Null (Object_Of_Range (First, Last, From))
      then Rename_In_Declare
        ("@Prefix", Object_Of_Range (First, Last, From),
         Fill
           (Sym, Arr, Bound_Of_Object (First, Pos),
            Bound_Of_Object (Last, Pos), Value, From, Pos, Index_Name), Pos)
      else Call
        (Member (Sym, """fill_range""", From, Pos),
         Lists.Make
           ((Arr, First, Last,
             Operation.Make
               (Name => Null_Optional_Tree,
                Operation_Kind => Operation.Lambda_Operation,
                Operation_Inputs => Lists.Make
                  ((1 => Param_Decl.Make
                      (Name => Id (Index_Name, Pos),
                       Kind => Param_Decl.Default_Param,
                       Locking => Param_Decl.Not_Locked,
                       Is_Optional => False,
                       Param_Type => Null_Optional_Tree,
                       Param_Default => Null_Optional_Tree))),
                Operation_Outputs => Lists.Empty_List,
                Global_Read_List => Lists.Empty_List,
                Global_Update_List => Lists.Empty_List,
                Preconditions => Null_Optional_Tree,
                Postconditions => Null_Optional_Tree,
                Is_Abstract => False,
                Is_Optional => False,
                Is_Def => True,
                Statements => Value))), Pos));

   -------------------
   -- Discriminants --
   -------------------

   function Owner (Sym : Sym_Ptr; Suffix : String) return Sym_Ptr is
   --  Return the type or subtype that declares what Find (Sym, Suffix)
   --  returns, or null
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Hidden (Next, Suffix) /= null then
            return Next;
         end if;
         Next := Parent (Next);
      end loop;
      return null;
   end Owner;

   function Nth_Component (Rec : Sym_Ptr; N : Positive) return Sym_Ptr;

   function Inherits_Discriminants (Sym : Sym_Ptr) return Sym_Ptr is
   --  If Sym is a type extension that inherits its discriminants, then
   --  return the extension itself, else null
      Next : Sym_Ptr := Sym;
      Result : Sym_Ptr := null;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null
           or else Hidden (Next, "Fixed") /= null
           or else (Result /= null
                    and then Hidden (Next, "Constraint") /= null);
           --  The last two are for "new D (7) with" and "new D7 with"
         if Hidden (Next, "Constrain") /= null then
            return Result;
         elsif Result = null and then Hidden (Next, "Extend") /= null then
            Result := Next;
         end if;
         Next := Record_Parent (Next);
      end loop;
      return null;
   end Inherits_Discriminants;

   function Has_Discriminants (Sym : Sym_Ptr) return Boolean is
     (Sym /= null
      and then (Find (Sym, "Constrain") /= null
                or else Inherits_Discriminants (Sym) /= null));

   function Is_Constrained (Sym : Sym_Ptr) return Boolean is
     (not Has_Discriminants (Sym) or else Find (Sym, "Constraint") /= null);

   function Has_Default_Discriminants (Sym : Sym_Ptr) return Boolean is
      Init : constant Sym_Ptr := Find (Sym, "Init");
      Extension : constant Sym_Ptr :=
        (if Sym = null or else Find (Sym, "Constrain") /= null then null
         else Inherits_Discriminants (Sym));
   begin
      if Extension /= null then
         return Has_Default_Discriminants (Record_Parent (Extension));
      elsif Init = null or else Find (Sym, "Constrain") = null
        or else Is_Null (Init.Definition)
      then
         return False;
      end if;
      declare
         Inputs : constant Lists.List := Operation.Tree
           (Tree_Ptr_Of (Init.Definition).all).Operation_Inputs;
      begin
         return not Lists.Is_Empty (Inputs)
           and then Tree_Ptr_Of (Lists.Nth_Element (Inputs, 1)).all in
             Param_Decl.Tree
           and then Not_Null (Param_Decl.Tree (Tree_Ptr_Of
             (Lists.Nth_Element (Inputs, 1)).all).Param_Default);
      end;
   end Has_Default_Discriminants;

   function Discriminant_Call
     (Sym : Sym_Ptr; Suffix : String; Operands : Lists.List;
      From : Region_Ptr; Pos : Position;
      Convert_Operands, Convert_Result : Boolean := False)
      return Optional_Tree is
   --  Return a call of Sym@Suffix.  A derived type has inherited it, so its
   --  operands and result might need conversions.
      Is_Derived : constant Boolean := Crosses_New_Type (Sym, Suffix);
      Its_Owner : constant Sym_Ptr := Owner (Sym, Suffix);
      Actuals : Lists.List := Operands;
      Result : Optional_Tree;
      Extension : constant Sym_Ptr :=
        (if Find (Sym, "Constrain") /= null then null
         else Inherits_Discriminants (Sym));
      Its_Parent : Sym_Ptr;
   begin
      if Extension /= null and then Suffix /= "Checked" then
         --  Do this for the parent type
         Its_Parent := Record_Parent (Extension);
         if Convert_Operands then
            Actuals := Lists.Empty_List;
            for I in 1 .. Lists.Length (Operands) loop
               Lists.Append (Actuals, Call
                 (Reference_To (Its_Parent, From, Pos),
                  Lists.Make ((1 => Lists.Nth_Element (Operands, I))), Pos));
            end loop;
         end if;
         Result := Discriminant_Call
           (Its_Parent, Suffix, Actuals, From, Pos, Convert_Operands,
            Convert_Result);
         if Convert_Result then
            Result := Call
              (Reference_To (Hidden (Extension, "Extend"), From, Pos),
               Lists.Make ((1 => Result)), Pos);
            if Extension /= Declared_Type (Sym) then
               Result := Call
                 (Reference_To (Declared_Type (Sym), From, Pos),
                  Lists.Make ((1 => Result)), Pos);
            end if;
         end if;
         return Result;
      end if;
      if Convert_Operands and then Is_Derived then
         Actuals := Lists.Empty_List;
         for I in 1 .. Lists.Length (Operands) loop
            Lists.Append (Actuals,
              (if Suffix = "Checked" and then I = 3
               then Lists.Nth_Element (Operands, I)  --  A Boolean value
               else Call
                 (Reference_To (Its_Owner, From, Pos),
                  Lists.Make ((1 => Lists.Nth_Element (Operands, I))), Pos)));
         end loop;
      end if;
      Result := Call
        (Reference_To (Find (Sym, Suffix), From, Pos), Actuals, Pos);
      if Convert_Result and then Is_Derived then
         Result := Call
           (Reference_To (Declared_Type (Sym), From, Pos),
            Lists.Make ((1 => Result)), Pos);
      end if;
      return Result;
   end Discriminant_Call;

   procedure Get_Bounds
     (Sym : Sym_Ptr; From : Region_Ptr; Pos : Position;
      Low, High : out Optional_Tree);

   function Constraint_Object
     (Sym : Sym_Ptr; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
     (Reference_To (Find (Sym, "Constraint"), From, Pos));
   --  Return a name for the constant with the discriminants that the
   --  constrained subtype Sym requires

   function Require
     (Value : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
   --  Return a Boolean expression that raises Constraint_Error if Value is
   --  not True
     (Call
        (Qualified_Name.Make
           (Prefix => Selection.Make
              (Prefix => Id ("Standard", Pos),
               Selector => Id ("Boolean", Pos)),
            Id => Id ("""check_range""", Pos)),
         Lists.Make ((Value, Standard_True (Pos), Standard_True (Pos))),
         Pos));

   function Is_Constant_Object
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
      Sym : Sym_Ptr;
   begin
      if Is_Null (Name) then
         return False;
      elsif Tree_Ptr_Of (Name).all in Selection.Tree then
         --  A component of a constant, or an object in a package
         return Is_Constant_Object
           (Selection.Tree (Tree_Ptr_Of (Name).all).Prefix, From);
      end if;
      Sym := Name_Symbol (Name, From);
      return Sym /= null and then Not_Null (Sym.Definition)
        and then
          ((Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
            and then Obj_Decl.Tree
              (Tree_Ptr_Of (Sym.Definition).all).Is_Const)
           or else
             (Tree_Ptr_Of (Sym.Definition).all in Param_Decl.Tree
              and then Param_Decl."=" (Param_Decl.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Kind,
                 Param_Decl.Default_Param)));
   end Is_Constant_Object;

   function Constraint_Bound
     (Constraint : Lists.List; Attribute : String; Dimension : Positive;
      From : Region_Ptr; Pos : Position) return Optional_Tree is
   --  Return a bound given by an index constraint
      Index : constant Optional_Tree :=
        Lists.Nth_Element (Constraint, Dimension);
   begin
      if not Is_Interval (Index) then
         return Bound_Or_Base
           (Type_Symbol (Index, From), Attribute, From, Pos);
      elsif Attribute = "First" then
         return Copy_Tree
           (Binary.Tree (Tree_Ptr_Of (Index).all).Left_Operand);
      else
         return Copy_Tree
           (Binary.Tree (Tree_Ptr_Of (Index).all).Right_Operand);
      end if;
   end Constraint_Bound;

   function Presence_Test
     (Sym : Sym_Ptr; N : Positive; Object : Optional_Tree;
      From : Region_Ptr; Pos : Position) return Optional_Tree;

   function Image_Component (Object, Selector : Optional_Tree)
     return Optional_Tree;

   function Attribute_Of
     (Object : Optional_Tree; Attribute : String; Dimension : Positive;
      Pos : Position) return Optional_Tree;

   function Is_Simple_Name (Name : Optional_Tree) return Boolean;

   function Representation_Attribute
     (Prefix : Optional_Tree; Attribute : String; From : Region_Ptr;
      Pos : Position; Object_Type : Sym_Ptr := null) return Optional_Tree is
      Name : constant String := Ada.Characters.Handling.To_Lower
        (Attribute (Attribute'First + 1 .. Attribute'Last));
      Type_Sym : Sym_Ptr := Type_Symbol (Prefix, From);
      Is_Object : constant Boolean := Type_Sym = null;
      Is_Bound : constant Boolean :=
        Is_Object and then not Is_Simple_Name (Prefix);
      --  Whether to evaluate Prefix first, to do it only once
      Sym, Clause : Sym_Ptr;

      function Object return Optional_Tree is
        (if Is_Bound then Id ("@Sized_Object", Pos) else Prefix);

      function Literal (N : Natural) return Optional_Tree is
         Img : constant String := Natural'Image (N);
      begin
         return Id (Img (Img'First + 1 .. Img'Last), Pos);
      end Literal;

      function Bits (Sym : Sym_Ptr) return Natural is
      --  Return the usual size of a scalar type
         Next : Sym_Ptr := Sym;
      begin
         for I in 1 .. Max_Chain loop
            exit when Next = null or else Next.Enclosing_Region = null;
            if Next.Enclosing_Region.Associated_Symbol /= null
              and then Sym_Name (Next.Enclosing_Region.Associated_Symbol) in
                "Standard" | "Boolean"
            then
               if Sym_Name (Next) = "Boolean" then
                  return 1;
               elsif Sym_Name (Next) = "Character" then
                  return 8;
               end if;
            end if;
            Next := Parent (Next);
         end loop;
         if Is_Strict_Ada_Region (Sym.Enclosing_Region) then
            declare
               Size : constant Natural := Value_Size (Sym);
            begin
               return (if Size = 0 then 64 else Size);
            end;
         end if;
         return 64;
      end Bits;

      function Rounded (Bits : Natural) return Natural is
        (if Bits <= 8 then 8 elsif Bits <= 16 then 16
         elsif Bits <= 32 then 32 else 64);
      --  Size of an object with that many bits

      function Index_Of (Rec : Sym_Ptr; Comp : Sym_Ptr) return Natural is
      --  Return how many components precede Comp
      begin
         for I in 1 .. 1000 loop
            exit when Nth_Component (Rec, I) = null;
            if Nth_Component (Rec, I) = Comp then
               return I - 1;
            end if;
         end loop;
         return 0;
      end Index_Of;
      function Is_Static (OT : Optional_Tree; Value : out Long_Long_Integer)
        return Boolean is
      --  Return True if the value of OT is known and can be a Literal
         Known : Boolean;
      begin
         Evaluate (OT, From, Value, Known);
         return Known and then Value in 0 .. 2 ** 30;
      end Is_Static;

      function Folded (OT : Optional_Tree) return Optional_Tree is
      --  Return a literal if the value is static, so that it is universal
         Value : Long_Long_Integer;
      begin
         return
           (if Is_Static (OT, Value) then Literal (Natural (Value)) else OT);
      end Folded;

      function Rounded_Up (OT : Optional_Tree; Unit : Positive)
        return Optional_Tree is
      --  Return the number of units that OT needs
         Value : Long_Long_Integer;
      begin
         return
           (if Is_Static (OT, Value)
            then Literal
              (Natural
                 ((Value + Long_Long_Integer (Unit) - 1) /
                    Long_Long_Integer (Unit)))
            else Binary.Make
              (Binary.Divide_Op,
               Binary.Make
                 (Binary.Plus_Op, OT, Literal (Unit - 1), Source_Pos => Pos),
               Literal (Unit), Source_Pos => Pos));
      end Rounded_Up;

      function In_Unit_Of_Attribute (Size : Optional_Tree)
        return Optional_Tree is
        (if Name = "max_size_in_storage_elements" then Rounded_Up (Size, 8)
         else Size);

      function With_Object (Size : Optional_Tree) return Optional_Tree is
      --  Return Size, preceded by the declaration of Object if necessary
         Is_Named : constant Boolean :=
           Is_Bound and then Subtype_Of (Prefix, From) /= null;
      begin
         if not Is_Bound then
            return Size;
         end if;
         return For_Loop_Construct.Make_Declare
           (Prologue => Lists.Make
              ((1 => Obj_Decl.Make
                  (Name => Identifier.Tree
                     (Tree_Ptr_Of (Id ("@Sized_Object", Pos)).all),
                   Is_Var => False,
                   Is_Const => True,
                   Is_Ref => Is_Named,
                   Is_Optional => False,
                   Obj_Type =>
                     (if Is_Named then Null_Optional_Tree
                      else Reference_To (Type_Sym, From, Pos)),
                   Obj_Value => Unresolved_Copy (Prefix)))),
            Value => Size,
            Source_Pos => Pos);
      end With_Object;

      function Size_Of_Record return Optional_Tree is
      --  Return the sum of the sizes of the components, where each needs a
      --  number of words.  For an unconstrained type, count the components
      --  of all variants.
      --  TBD: For a type, but not for an object, an array whose bounds
      --       depend on a discriminant counts as one word.
         Num_Words : Natural := 0;
         Rest : Optional_Tree;

         procedure Add (Comp : Sym_Ptr; Index : Positive) is
            Its_Type : constant Sym_Ptr := Symbol_Type (Comp);
            Is_Present, Size : Optional_Tree;
            Value : Long_Long_Integer;
         begin
            if Is_Object then
               Is_Present := Presence_Test
                 (Type_Sym, Index, Object, From, Pos);
            elsif Find (Type_Sym, "Constraint") /= null then
               --  This constant has the values of the discriminants
               Is_Present := Presence_Test
                 (Type_Sym, Index, Reference_To
                    (Find (Type_Sym, "Constraint"), From, Pos), From, Pos);
            end if;
            if Its_Type = null or else Is_Scalar (Its_Type)
              or else (for some C of Sym_Name (Comp) => C = '@')
              or else not
                (Is_Array (Its_Type)
                 or else
                   (Is_Record (Its_Type)
                    and then Is_Strict_Ada_Region (Its_Type.Enclosing_Region)))
            then
               Size := Literal (1);
            elsif Is_Object then
               Size := Rounded_Up
                 (Representation_Attribute
                    (Image_Component (Object, Id (Sym_Name (Comp), Pos)),
                     "@size", From, Pos, Object_Type => Its_Type), 64);
            elsif Is_Array (Its_Type)
              and then Is_Null (Bound (Its_Type, "First", 1, From, Pos))
            then
               Size := Literal (1);
            else
               Size := Rounded_Up
                 (Representation_Attribute
                    (Reference_To (Its_Type, From, Pos), "@size", From, Pos),
                  64);
            end if;
            if Is_Null (Is_Present) and then Is_Static (Size, Value) then
               Num_Words := Num_Words + Natural (Value);
               return;
            elsif Not_Null (Is_Present) then
               Size := Conditional.Make
                 (Source_Pos => Pos,
                  Kind => Conditional.If_Expr,
                  Cond => Is_Present,
                  Then_Part => Size,
                  Else_Part => Literal (0));
            end if;
            Rest :=
              (if Is_Null (Rest) then Size
               else Binary.Make
                 (Binary.Plus_Op, Rest, Size, Source_Pos => Pos));
         end Add;

         Result : Optional_Tree;
      begin
         for I in 1 .. 1000 loop
            exit when Nth_Component (Type_Sym, I) = null;
            Add (Nth_Component (Type_Sym, I), I);
         end loop;
         if Is_Null (Rest) then
            return Literal (64 * Num_Words);
         end if;
         Result := Binary.Make
           (Binary.Times_Op,
            Binary.Make
              (Binary.Plus_Op, Rest, Literal (Num_Words), Source_Pos => Pos),
            Literal (64), Source_Pos => Pos);
         Tree_Ptr_Of (Result).Sees_Full_View := True;
         return With_Object (Result);
      end Size_Of_Record;

      function Size_Of_Array (Comp_Size : Optional_Tree)
        return Optional_Tree is
      --  Return the number of components times their size
         Is_Constrained : constant Boolean :=
           Not_Null (Bound (Type_Sym, "First", 1, From, Pos));
         Result : Optional_Tree := Comp_Size;
      begin
         if not Is_Constrained and then not Is_Object then
            return Literal (64);
         end if;
         for I in 1 .. 100 loop
            Result := Binary.Make
              (Binary.Times_Op,
               Attribute_Of
                 ((if Is_Constrained then Reference_To (Type_Sym, From, Pos)
                   else Object), "Length", I, Pos),
               Result, Source_Pos => Pos);
            exit when Find (Row_Type (Type_Sym, I), "Row") = null;
         end loop;
         return
           (if Is_Constrained then Folded (Result) else With_Object (Result));
      end Size_Of_Array;
   begin
      if Name in "position" | "first_bit" | "last_bit" then
         if Is_Null (Prefix)
           or else Tree_Ptr_Of (Prefix).all not in Selection.Tree
         then
            return Null_Optional_Tree;
         end if;
         declare
            Sel : Selection.Tree renames
              Selection.Tree (Tree_Ptr_Of (Prefix).all);
         begin
            if Tree_Ptr_Of (Sel.Selector).all not in Identifier.Tree then
               return Null_Optional_Tree;
            end if;
            Sym := Subtype_Of (Sel.Prefix, From);
            Clause :=
              (if Sym = null then null
               else Find
                 (Sym, Ada.Characters.Handling.To_Lower
                    (Strings.To_String (Identifier.Tree
                       (Tree_Ptr_Of (Sel.Selector).all).Str)) & "@" & Name));
            if Clause /= null then
               return Reference_To (Clause, From, Pos);
            end if;
            return Literal
              (if Name = "last_bit" then 63
               elsif Name = "first_bit" or else Sym = null then 0
               else 8 * Index_Of (Sym, Component (Sym, Sel.Selector)));
         end;
      elsif Name not in "size" | "object_size" | "alignment"
        | "component_size" | "storage_size" | "stream_size"
        | "max_size_in_storage_elements" | "descriptor_size"
      then
         return Null_Optional_Tree;
      end if;

      if Is_Object then
         Sym := Name_Symbol (Prefix, From);
         if Sym /= null and then Sym.Enclosing_Region /= null then
            Clause := Hidden (Sym, Name);
         end if;
         Type_Sym :=
           (if Object_Type /= null then Object_Type
            else Subtype_Of (Prefix, From));
      end if;
      if Clause = null and then Type_Sym /= null then
         Clause := Find (Type_Sym, Name);
      end if;
      if Clause /= null then
         return
           (if Name = "storage_size" then Reference_To (Clause, From, Pos)
            else Folded (Reference_To (Clause, From, Pos)));
      elsif Name = "storage_size" then
         return Literal (1_000_000);
      elsif Name = "alignment" then
         return Literal (if Type_Sym /= null and then Bits (Type_Sym) <= 8
                         then 1 else 8);
      elsif Name = "stream_size" then
         return Literal
           (if Type_Sym = null or else Stream_Bytes (Type_Sym) = 0 then 64
            else 8 * abs Stream_Bytes (Type_Sym));
      elsif Type_Sym = null then
         return Literal (64);
      elsif Is_Array (Type_Sym) then
         declare
            Comp : constant Sym_Ptr := Find (Row_Type (Type_Sym, 100), "Comp");
            Comp_Size : constant Optional_Tree :=
              (if Find (Type_Sym, "component_size") /= null
               then Folded (Reference_To
                 (Find (Type_Sym, "component_size"), From, Pos))
               elsif Comp = null then Literal (64)
               else Representation_Attribute
                 (Reference_To (Comp, From, Pos), "@object_size", From, Pos));
         begin
            return
              (if Name = "component_size" then Comp_Size
               else In_Unit_Of_Attribute (Size_Of_Array (Comp_Size)));
         end;
      elsif Is_Record (Type_Sym) then
         return In_Unit_Of_Attribute (Size_Of_Record);
      else
         return Literal
           (if Name = "max_size_in_storage_elements" then 8
            elsif Is_Object or else Name = "object_size"
            then Rounded (Bits (Type_Sym))
            else Bits (Type_Sym));
      end if;
   end Representation_Attribute;

   function Constrained_By_Prefix
     (T : Invocation.Tree; From : Region_Ptr) return Optional_Tree is
      Sym : Sym_Ptr;
      Pos : constant Position := Invocation.Find_Source_Pos (T);
      Value : Optional_Tree;
      Problem : Aggregate_Problem;
   begin
      if T.Kind /= Invocation.Class_Aggregate or else Is_Null (T.Prefix)
        or else Tree_Ptr_Of (T.Prefix).all not in Invocation.Tree
      then
         return Null_Optional_Tree;
      end if;
      declare
         Indication : Invocation.Tree renames
           Invocation.Tree (Tree_Ptr_Of (T.Prefix).all);
      begin
         Sym := Type_Symbol (Indication.Prefix, From);
         Value := Lists.Nth_Element (T.Operands, 1);
         if Sym = null then
            return Null_Optional_Tree;
         elsif Has_Discriminants (Sym) then
            return Discriminant_Call
              (Sym, "Checked",
               Lists.Make
                 ((Constrained_Value
                     (Sym, "Constrain", Indication.Operands, From, Pos),
                   Value)),
               From, Pos, Convert_Operands => True, Convert_Result => True);
         elsif not Is_Array (Sym) then
            return Null_Optional_Tree;
         end if;
         if Is_Aggregate (Value) then
            Value := Array_Aggregate
              (Sym, Invocation.Tree (Tree_Ptr_Of (Value).all).Operands,
               From, Pos, Problem, Constraint => Indication.Operands);
            if Strings."/=" (Problem.Text, Strings.Null_U_String) then
               Sem_Error
                 (Strings.To_String (Problem.Text), Src_Pos => Problem.Place);
               return Null_Optional_Tree;
            end if;
         end if;
         return Call
           (Member (Sym, """slide""", From, Pos),
            Lists.Make
              ((Value,
                Constraint_Bound
                  (Indication.Operands, "First", 1, From, Pos),
                Constraint_Bound
                  (Indication.Operands, "Last", 1, From, Pos))), Pos);
      end;
   end Constrained_By_Prefix;

   function Literal_Length (Value : Optional_Tree) return Integer is
   --  Return the number of components if Value is a string literal or a
   --  positional aggregate, else -1
   begin
      if Tree_Ptr_Of (Value).all in Identifier.Tree then
         declare
            Str : constant String := Strings.To_String
              (Identifier.Tree (Tree_Ptr_Of (Value).all).Str);
         begin
            if Str'Length < 2 or else Str (Str'First) /= '"' then
               return -1;
            end if;
            return Count : Integer := 0 do
               declare
                  I : Positive := Str'First + 1;
               begin
                  while I < Str'Last loop
                     --  Skip the character after a backslash
                     I := I + (if Str (I) = '\' then 2 else 1);
                     Count := Count + 1;
                  end loop;
               end;
            end return;
         end;
      elsif Is_Aggregate (Value)
        and then Is_Null (Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix)
      then
         declare
            Items : constant Lists.List :=
              Invocation.Tree (Tree_Ptr_Of (Value).all).Operands;
         begin
            return (if Lists.Is_Empty (Items)
                      or else (for some I in 1 .. Lists.Length (Items) =>
                        Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all in
                          Reference.Tree)
                    then -1 else Lists.Length (Items));
         end;
      else
         return -1;
      end if;
   end Literal_Length;

   function Bounds_Match
     (Sym, Bounds_Type : Sym_Ptr; Value : Optional_Tree; From : Region_Ptr;
      Pos : Position) return Optional_Tree is
   --  Return a test of whether the bounds of Value, of the array type Sym,
   --  are those of the constrained subtype Bounds_Type
      Test : Optional_Tree;

      function Object_Bound (Attribute : String; Dimension : Positive)
        return Optional_Tree is
         Img : constant String := Positive'Image (Dimension);
      begin
         return Call
           (Property.Make
              (Operand => Copy_Tree (Value),
               Property_Id => Id ("@" & Attribute, Pos),
               Source_Pos => Pos),
            Lists.Make ((1 => Id (Img (Img'First + 1 .. Img'Last), Pos))),
            Pos);
      end Object_Bound;
   begin
      for Dimension in 1 .. Max_Chain loop
         exit when Dimension > 1 and then Row_Type (Sym, Dimension) =
           Row_Type (Sym, Dimension - 1);
         for Is_Last in Boolean loop
            declare
               Attribute : constant String :=
                 (if Is_Last then "Last" else "First");
               Equal : constant Optional_Tree := Binary.Make
                 (Binary.Equal_Op, Object_Bound (Attribute, Dimension),
                  Bound (Bounds_Type, Attribute, Dimension, From, Pos),
                  Source_Pos => Pos, Is_Predefined => True);
            begin
               Test :=
                 (if Is_Null (Test) then Equal
                  else Binary.Make
                    (Binary.And_Then_Op, Test, Equal, Source_Pos => Pos));
            end;
         end loop;
      end loop;
      return Test;
   end Bounds_Match;

   function Access_Fits
     (Sym : Sym_Ptr; Value : Optional_Tree; From : Region_Ptr;
      Pos : Position) return Optional_Tree is
   --  Return a test of whether Value satisfies the constraint of the access
   --  subtype Sym, if any
      Target : constant Sym_Ptr := Designated_Type (Sym);
      Test : Optional_Tree := Null_Optional_Tree;

      function Deref (Ptr : Optional_Tree) return Optional_Tree is
        (Call (Id ("""deref""", Pos), Lists.Make ((1 => Ptr)), Pos));
   begin
      if Target = null
        or else (Find (Sym, "Constraint") = null
                 and then Find (Sym, "First_1") = null)
      then
         return Standard_True (Pos);
      elsif Is_Array (Target) then
         Test := Bounds_Match
           (Target, Sym, Deref (Copy_Tree (Value)), From, Pos);
      elsif Has_Discriminants (Target) then
         Test := Discriminant_Call
           (Target, "Matches",
            Lists.Make
              ((Deref (Constraint_Object (Sym, From, Pos)),
                Deref (Copy_Tree (Value)))),
            From, Pos, Convert_Operands => True);
      else
         return Standard_True (Pos);
      end if;
      return Binary.Make
        (Binary.Or_Else_Op,
         Binary.Make
           (Binary.Equal_Op, Copy_Tree (Value), Id ("null", Pos),
            Source_Pos => Pos, Is_Predefined => True),
         Test, Source_Pos => Pos);
   end Access_Fits;

   function Constrained_Value
     (Sym : Sym_Ptr; Suffix : String; Constraint : Lists.List;
      From : Region_Ptr; Pos : Position) return Optional_Tree is
   begin
      if Sym = null then
         return Null_Optional_Tree;
      elsif Suffix = "Fits" then
         --  See Declare_Fits in ada_strict.y
         return Access_Fits
           (Sym, Lists.Nth_Element (Constraint, 1), From, Pos);
      elsif Designated_Type (Sym) /= null then
         --  Return an access value that designates a constrained object
         declare
            Object : constant Optional_Tree := Constrained_Value
              (Designated_Type (Sym), Suffix, Constraint, From, Pos);
         begin
            return
              (if Is_Null (Object) then Null_Optional_Tree
               else Call (Id ("""new_object""", Pos),
                          Lists.Make ((1 => Object)), Pos));
         end;
      elsif Suffix = "Same" then
         --  See Extension_Functions in ada_strict.y
         return
           (if not Has_Discriminants (Sym) then Standard_True (Pos)
            else Require
              (Discriminant_Call
                 (Sym, "Matches",
                  Lists.Make
                    ((Call (Reference_To (Sym, From, Pos),
                            Lists.Make
                              ((1 => Lists.Nth_Element (Constraint, 1))),
                            Pos),
                      Call (Reference_To (Sym, From, Pos),
                            Lists.Make
                              ((1 => Lists.Nth_Element (Constraint, 2))),
                            Pos))),
                  From, Pos, Convert_Operands => True), From, Pos));
      elsif Is_Array (Sym) then
         return Default_Value (Sym, From, Pos, Constraint => Constraint);
      elsif not Has_Discriminants (Sym) then
         return Null_Optional_Tree;
      else
         return Discriminant_Call
           (Sym, Suffix, Constraint, From, Pos, Convert_Result => True);
      end if;
   end Constrained_Value;

   function Checked_Against
     (Object, Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr;
      Is_Needed, Depends_On_Object : Boolean := False) return Optional_Tree
   is
      Operands : Lists.List;
   begin
      if not Has_Discriminants (Sym) or else Is_Constrained (Sym)
        or else
          (Has_Default_Discriminants (Sym)
           and then not (Is_Needed or Depends_On_Object))
      then
         return Value;
      end if;
      Operands := Lists.Make ((Object, Value));
      if Depends_On_Object then
         Lists.Append (Operands, Property.Make
           (Operand => Copy_Tree (Object),
            Property_Id => Id ("@Constrained", Find_Source_Pos (Value)),
            Source_Pos => Find_Source_Pos (Value)));
      end if;
      return Discriminant_Call
        (Sym, "Checked", Operands, From,
         Find_Source_Pos (Value),
         Convert_Operands => True, Convert_Result => True);
   end Checked_Against;

   function With_Null_Check
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr)
      return Optional_Tree;
   --  If access subtype Sym excludes null, then return Value with a check

   function Default_Value
     (Sym : Sym_Ptr; From : Region_Ptr; Pos : Position;
      Bounds_Sym : Sym_Ptr := null; Dimension : Positive := 1;
      Constraint : Lists.List := Lists.Empty_List) return Optional_Tree is
      Bounds_From : constant Sym_Ptr :=
        (if Bounds_Sym = null then Sym else Bounds_Sym);
      Init : Sym_Ptr;

      function Index_Bound (Attribute : String) return Optional_Tree is
        (if Lists.Length (Constraint) < Dimension
         then Bound (Bounds_From, Attribute, Dimension, From, Pos)
         else Constraint_Bound (Constraint, Attribute, Dimension, From, Pos));
   begin
      if Sym = null then
         return Null_Optional_Tree;
      elsif Excludes_Null (Sym) then
         --  The default value null fails the check, RM 3.3.1 (18)
         return With_Null_Check (Id ("null", Pos), Sym, From);
      elsif Is_Array (Sym) then
         declare
            Low : Optional_Tree := Index_Bound ("First");
            High : Optional_Tree := Index_Bound ("Last");
            Comp : constant Sym_Ptr := Find (Sym, "Comp");
            Row : constant Sym_Ptr := Find (Sym, "Row");
            Comp_Sym : constant Sym_Ptr := Comp;
            Comp_Value : Optional_Tree;
            Problem : Aggregate_Problem;
         begin
            if Is_Null (Low) then
               Low := Bound (Sym, "First", 1, From, Pos);
               High := Bound (Sym, "Last", 1, From, Pos);
            end if;
            if Is_Null (Low) then
               --  An unconstrained array starts as an empty one, with the
               --  first value of the index subtype as its lower bound
               return Array_Aggregate
                 (Sym, Lists.Empty_List, From, Pos, Problem);
            end if;
            Comp_Value :=
              (if Row /= null
               then Default_Value
                 (Row, From, Pos, Bounds_From, Dimension + 1, Constraint)
               elsif Find (Sym, "Initial_Comp") /= null
               then Reference_To (Find (Sym, "Initial_Comp"), From, Pos)
               else Default_Value (Comp_Sym, From, Pos));
            if Is_Null (Comp_Value) then
               Comp_Value := Id ("null", Pos);
            elsif not Is_Evaluated_Once (Comp_Value, From) then
               return Fill
                 (Sym,
                  Call (Member (Sym, """[]""", From, Pos),
                        Lists.Empty_List, Pos),
                  Low, High, Comp_Value, From, Pos);
            end if;
            return Call
              (Member (Sym, """create""", From, Pos),
               Lists.Make ((Interval (Low, High, Pos), Comp_Value)), Pos);
         end;
      end if;

      if Has_Discriminants (Sym) and then Is_Constrained (Sym) then
         return Discriminant_Call
           (Sym, "Init_From",
            Lists.Make ((1 => Constraint_Object (Sym, From, Pos))),
            From, Pos, Convert_Operands => True, Convert_Result => True);
      end if;

      if Has_Discriminants (Sym)
        and then not Has_Default_Discriminants (Sym)
      then
         --  This is not a legal object, but it occurs in the T@Init of an
         --  extension that inherits the discriminants, which is not used.
         --  TBD: Complain in other cases
         return Null_Optional_Tree;
      end if;

      Init := Find (Sym, "Initial");
      if Init /= null then
         --  The type has aspect Default_Value
         return Result : Optional_Tree := Reference_To (Init, From, Pos) do
            if Crosses_New_Type (Sym, "Initial") then
               Result := Call
                 (Reference_To (Sym, From, Pos), Lists.Make ((1 => Result)),
                  Pos);
            end if;
            Result := Checked (Result, Sym, From);
         end return;
      end if;

      Init := Find (Sym, "Init");
      if Init /= null then
         return Result : Optional_Tree :=
           Call (Reference_To (Init, From, Pos), Lists.Empty_List, Pos)
         do
            if Crosses_New_Type (Sym, "Init") then
               --  A derived type inherits the defaults of its parent
               Result := Call
                 (Reference_To (Sym, From, Pos), Lists.Make ((1 => Result)),
                  Pos);
            end if;
         end return;
      end if;
      return Null_Optional_Tree;
   end Default_Value;

   function Has_Controlled_Part (Sym : Sym_Ptr) return Boolean is
   --  Return True if objects of the type Sym have a controlled part
     (Sym.Sem_Info /= null
      and then Sym.Sem_Info.all in Type_Semantic_Info'Class
      and then Static.Has_Controlled_Part (Type_Sem_Ptr (Sym.Sem_Info)));

   function Controlled_Copy
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
     (if Sym = null or else not Has_Controlled_Part (Sym) then Value
      else Call
        (Qualified_Name.Make
           (Prefix => Invocation.Make
              (Kind => Invocation.Module_Instantiation,
               Prefix => Qualified_Name.Make
                 (Prefix => Qualified_Name.Make
                    (Prefix => Id ("A2X", Pos), Id => Id ("Core", Pos)),
                  Id => Id ("Controlled_Support", Pos)),
               Operands => Lists.Make ((1 => Reference_To (Sym, From, Pos))),
               Source_Pos => Pos),
            Id => Id ("""copy""", Pos)),
         Lists.Make ((1 => Unresolved_Copy (Value))), Pos));

   function Has_Composite_Components (Sym : Sym_Ptr) return Boolean is
      Comp : constant Sym_Ptr := Find (Sym, "Comp");
   begin
      return Find (Sym, "Row") /= null
        or else
          (Comp /= null
           and then
             (Is_Array (Comp) or else Is_Record (Comp)
              or else Has_Controlled_Part (Comp)));
   end Has_Composite_Components;

   function Is_Null_Literal (OT : Optional_Tree) return Boolean is
     (Tree_Ptr_Of (OT).all in Identifier.Tree
      and then Subtree_Image (OT) = "null");

   function Without_Integer (Interval : Optional_Tree) return Optional_Tree;

   function Inside_Parentheses (Expr : Optional_Tree) return Optional_Tree;

   procedure Check_Array_Choices
     (Choices : Lists.List; Has_Others : Boolean; Index : Sym_Ptr;
      From : Region_Ptr; Problem : in out Aggregate_Problem);
   --  Check the choices of an array aggregate, except for "others",
   --  RM 4.3.3 (17/6, 18/3)

   procedure Get_Iterator_Type
     (Sym : Sym_Ptr; Its_Type, Has_Element, Cursor : out Sym_Ptr);
   --  If the type Sym comes from an iterator type of an instance of
   --  Ada.Iterator_Interfaces, perhaps by derivation, then return this type
   --  and two declarations of the instance, else set Its_Type to null

   function Array_Aggregate
     (Sym : Sym_Ptr; Operands : Lists.List;
      From : Region_Ptr; Pos : Position;
      Problem : in out Aggregate_Problem;
      Bounds_Sym : Sym_Ptr := null; Dimension : Positive := 1;
      Constraint : Lists.List := Lists.Empty_List;
      Is_Literal : Boolean := False)
      return Optional_Tree is
      Bounds_From : constant Sym_Ptr :=
        (if Bounds_Sym = null then Sym else Bounds_Sym);
      Row : constant Sym_Ptr := Find (Sym, "Row");
      Comp : constant Sym_Ptr := Find (Sym, "Comp");
      Index : constant Sym_Ptr := Find (Sym, "Index_1");
      Has_Bounds : Boolean := True;
      Result : Optional_Tree;
      Num_Positional : Natural := 0;

      function Low_Bound return Optional_Tree is
         Low : Optional_Tree :=
           (if Lists.Length (Constraint) >= Dimension
            then Constraint_Bound (Constraint, "First", Dimension, From, Pos)
            else Bound (Bounds_From, "First", Dimension, From, Pos));
      begin
         if Is_Null (Low) then
            Low := Bound (Sym, "First", 1, From, Pos);
         end if;
         return Low;
      end Low_Bound;

      function High_Bound return Optional_Tree is
         High : Optional_Tree :=
           (if Lists.Length (Constraint) >= Dimension
            then Constraint_Bound (Constraint, "Last", Dimension, From, Pos)
            else Bound (Bounds_From, "Last", Dimension, From, Pos));
      begin
         if Is_Null (High) then
            High := Bound (Sym, "Last", 1, From, Pos);
         end if;
         return High;
      end High_Bound;

      function Is_Allocator (OT : Optional_Tree) return Boolean is
        (Tree_Ptr_Of (OT).all in Invocation.Tree
         and then Not_Null (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix)
         and then Tree_Ptr_Of (Invocation.Tree
           (Tree_Ptr_Of (OT).all).Prefix).all in Identifier.Tree
         and then Subtree_Image
           (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix) = """new_object""");

      procedure Fail (Message : String; Where : Optional_Tree);

      function Value (Item : Optional_Tree; Is_Copied : Boolean := False)
        return Optional_Tree is
      --  Return the value for a component.  Is_Copied is True if a copy of a
      --  controlled value is made elsewhere.
         Comp_Type : constant Sym_Ptr := (if Row /= null then Row else Comp);
         OT : constant Optional_Tree :=
           (if Comp_Type /= null and then Is_Array (Comp_Type)
            then In_Parentheses (Item) else Item);
         Result : Optional_Tree := OT;
      begin
         if Is_Box (OT) then
            if Row = null and then Find (Sym, "Initial_Comp") = null
              and then Comp /= null and then Not_Null (Comp.Definition)
              and then not Unconstrained.Has_Initial_Value
                (Type_Decl.Tree (Tree_Ptr_Of (Comp.Definition).all)
                   .Type_Definition, From)
            then
               Fail ("a component of an indefinite subtype needs a value",
                     Item);
            end if;
            Result :=
              (if Row /= null
               then Default_Value
                 (Row, From, Pos, Bounds_From, Dimension + 1, Constraint)
               elsif Find (Sym, "Initial_Comp") /= null
               then Reference_To (Find (Sym, "Initial_Comp"), From, Pos)
               else Upheld_Default
                 (Default_Value (Comp, From, Pos), Comp, From));
            if Is_Null (Result) then
               Result := Id ("null", Pos);
            end if;
         elsif Is_Aggregate (OT)
           and then Is_Null
             (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix)
           and then Comp_Type /= null and then Is_Array (Comp_Type)
         then
            Result := Array_Aggregate
              (Comp_Type, Invocation.Tree (Tree_Ptr_Of (OT).all).Operands,
               From, Pos, Problem,
               Bounds_Sym => (if Row /= null then Bounds_From else null),
               Dimension => (if Row /= null then Dimension + 1 else 1),
               Constraint =>
                 (if Row /= null then Constraint else Lists.Empty_List));
            if Is_Null (Result) then
               Has_Bounds := False;
            end if;
         elsif Row = null then
            Result := Checked (Result, Comp, From);
            if Comp /= null and then Is_Allocator (Result) then
               --  The value might become the body of a lambda, and the type
               --  of its result is not known in advance
               Result := Qualified
                 (Reference_To (Comp, From, Pos), Unresolved_Copy (Result), Pos);
            end if;
            if Comp /= null and then not Is_Copied
              and then not Is_Aggregate (Result)
              and then not Is_Null_Literal (Result)
            then
               Result := Controlled_Copy (Result, Comp, From, Pos);
            end if;
         end if;
         return Result;
      end Value;

      function Is_Iterated (OT : Optional_Tree) return Boolean is
      --  Return True for "for I in Choices => Value"
        (Not_Null (OT) and then Is_Comprehension (OT));

      function Iterator_Of (OT : Optional_Tree) return Optional_Tree is
        (Lists.Nth_Element
           (For_Loop_Construct.Tree (Tree_Ptr_Of (OT).all).Iterators, 1));

      function Has_Iterator (OT : Optional_Tree) return Boolean is
      --  Return True for "for X of Name => Value", and for "for C in Name =>
      --  Value" if Name is an iterator
      begin
         if not Is_Iterated (OT) then
            return False;
         end if;
         declare
            Iter : Iterator.Tree renames
              Iterator.Tree (Tree_Ptr_Of (Iterator_Of (OT)).all);
            Its_Type, Has_Element, Cursor : Sym_Ptr;
         begin
            if Iterator."=" (Iter.Kind, Iterator.Each_Value) then
               return True;
            elsif Not_Null (Iter.Obj_Type) or else Is_Null (Iter.Obj_Value)
              or else Tree_Ptr_Of (Iter.Obj_Value).all in Binary.Tree
              or else Type_Symbol (Iter.Obj_Value, From) /= null
            then
               return False;
            end if;
            Get_Iterator_Type
              (Extended_Type (Iter.Obj_Value, From), Its_Type, Has_Element,
               Cursor);
            return Its_Type /= null;
         end;
      end Has_Iterator;

      function Choices_Of (OT : Optional_Tree) return Optional_Tree is
      --  Return the choices of an association, or null
      begin
         if Tree_Ptr_Of (OT).all in Reference.Tree then
            return Reference.Tree (Tree_Ptr_Of (OT).all).Key;
         elsif Is_Iterated (OT) then
            declare
               Iter : Iterator.Tree renames
                 Iterator.Tree (Tree_Ptr_Of (Iterator_Of (OT)).all);
            begin
               return
                 (if Is_Null (Iter.Obj_Value) then Iter.Obj_Type
                  elsif Is_Interval (Iter.Obj_Value)
                  then Without_Integer (Iter.Obj_Value)
                  else Iter.Obj_Value);
            end;
         end if;
         return Null_Optional_Tree;
      end Choices_Of;

      function Is_Others (OT : Optional_Tree) return Boolean is
        (Is_Box (Choices_Of (OT)));

      function Param_Name (OT : Optional_Tree) return String is
      --  Return the name of the index parameter of an iterated component
        (Strings.To_String (Identifier.Tree (Tree_Ptr_Of
           (Iterator.Tree (Tree_Ptr_Of (Iterator_Of (OT)).all).Name).all)
              .Str));

      function Iterated_Value (OT : Optional_Tree) return Optional_Tree is
      --  Return a copy of the value of an iterated component, for one choice.
      --  Declare the index parameter, so that it is a constant of the index
      --  subtype, RM 4.3.3 (20.1/5).
        (For_Loop_Construct.Make_Declare
           (Prologue => Lists.Make ((1 => Obj_Decl.Make
              (Name => Identifier.Tree
                 (Tree_Ptr_Of (Id (Param_Name (OT), Pos)).all),
               Is_Var => False,
               Is_Const => True,
               Is_Ref => False,
               Is_Optional => False,
               Obj_Type => Reference_To (Index, From, Pos),
               Obj_Value => Id ("@Index", Pos)))),
            Value => Value (Instances.Deep_Copy
              (For_Loop_Construct.Tree (Tree_Ptr_Of (OT).all).Loop_Body)),
            Source_Pos => Pos));

      function Failed return Boolean is
        (Strings."/=" (Problem.Text, Strings.Null_U_String));

      procedure Fail (Message : String; Where : Optional_Tree) is
      --  Remember the first problem
      begin
         if not Failed then
            Problem := (Strings.String_Lookup (Message),
                        Find_Source_Pos (Where));
         end if;
      end Fail;

      procedure Check_Iterated (Opnd : Optional_Tree) is
      --  Check the syntax of an iterated component.  The parser does not
      --  know whether it belongs to an array.
         T : For_Loop_Construct.Tree renames
           For_Loop_Construct.Tree (Tree_Ptr_Of (Opnd).all);
      begin
         if Not_Null (T.Loop_Body)
           and then Tree_Ptr_Of (T.Loop_Body).all in Reference.Tree
         then
            Fail ("""use"" is not permitted in an array aggregate",
                  T.Loop_Body);
         elsif Not_Null (T.Filter) and then not Has_Iterator (Opnd) then
            Fail ("A filter is not permitted after a list of choices",
                  T.Filter);
         end if;
      end Check_Iterated;

      procedure Put_Range (Low, High, Comp_Value : Optional_Tree) is
         Is_Fixed : constant Boolean := Is_Evaluated_Once (Comp_Value, From);
      begin
         if Is_Fixed and then Lists.Length (Operands) = 1
           and then Is_Interval (Reference.Tree (Tree_Ptr_Of
             (Lists.Nth_Element (Operands, 1)).all).Key)
         then
            --  The only choice, which might be a null range
            Result := Call
              (Member (Sym, """create""", From, Pos),
               Lists.Make ((Interval (Low, High, Pos), Comp_Value)), Pos);
         elsif Is_Fixed
           and then Not_Null (Object_Of_Range (Low, High, From))
         then
            Result := Rename_In_Declare
              ("@Prefix", Object_Of_Range (Low, High, From),
               Call
                 (Member (Sym, """put_range""", From, Pos),
                  Lists.Make
                    ((Result, Bound_Of_Object (Low, Pos),
                      Bound_Of_Object (High, Pos), Comp_Value)), Pos),
               Pos);
         elsif Is_Fixed then
            Result := Call
              (Member (Sym, """put_range""", From, Pos),
               Lists.Make ((Result, Low, High, Comp_Value)), Pos);
         else
            Result := Fill (Sym, Result, Low, High, Comp_Value, From, Pos);
         end if;
      end Put_Range;

      procedure Add_Choice
        (Choice, Comp_Value : Optional_Tree; Is_Listed : Boolean := False) is
      --  Add the components for a choice to Result.  Is_Listed is True if it
      --  is one of several choices.
         Choice_Sym : Sym_Ptr;
      begin
         if Tree_Ptr_Of (Choice).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
             Binary.Combine_Op
         then
            Add_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand,
               Comp_Value, Is_Listed => True);
            Add_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand,
               Comp_Value, Is_Listed => True);
         elsif Is_Interval (Choice) then
            Put_Range
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand,
               Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand,
               Comp_Value);
         else
            Choice_Sym := Type_Symbol (Choice, From);
            if Has_Predicate (Choice_Sym) then
               declare
                  Values : Optional_Tree := Choice;
               begin
                  Expand_Choice (Values, From);
                  if Tree_Ptr_Of (Values).all in Binary.Tree
                    or else Type_Symbol (Values, From) = null
                  then
                     Add_Choice (Values, Comp_Value, Is_Listed);
                  end if;
               end;
            elsif Choice_Sym /= null then
               Put_Range
                 (Bound_Or_Base (Choice_Sym, "First", From, Pos),
                  Bound_Or_Base (Choice_Sym, "Last", From, Pos),
                  Comp_Value);
            elsif Is_Listed and then not Is_Evaluated_Once (Comp_Value, From)
            then
               --  Each evaluation finalizes its own objects, RM 7.6.1 (3/6)
               Put_Range (Choice, Unresolved_Copy (Choice), Comp_Value);
            else
               Result := Call
                 (Member (Sym, "Put_One", From, Pos),
                  Lists.Make ((Result, Choice, Comp_Value)), Pos);
            end if;
         end if;
      end Add_Choice;

      procedure Add_Iterated (Choice, Opnd : Optional_Tree) is
      --  Add the components for a choice of an iterated component to Result
         Choice_Sym : Sym_Ptr;

         procedure Fill_Range (Low, High : Optional_Tree) is
         begin
            Result := Fill
              (Sym, Result, Low, High, Iterated_Value (Opnd), From, Pos);
         end Fill_Range;
      begin
         if Tree_Ptr_Of (Choice).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
             Binary.Combine_Op
         then
            Add_Iterated
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand, Opnd);
            Add_Iterated
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand, Opnd);
         elsif Is_Interval (Choice) then
            Fill_Range
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand,
               Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand);
         else
            Choice_Sym := Type_Symbol (Choice, From);
            if Has_Predicate (Choice_Sym) then
               declare
                  Values : Optional_Tree := Choice;
               begin
                  Expand_Choice (Values, From);
                  if Tree_Ptr_Of (Values).all in Binary.Tree
                    or else Type_Symbol (Values, From) = null
                  then
                     Add_Iterated (Values, Opnd);
                  end if;
               end;
            elsif Choice_Sym /= null then
               Fill_Range
                 (Bound_Or_Base (Choice_Sym, "First", From, Pos),
                  Bound_Or_Base (Choice_Sym, "Last", From, Pos));
            else
               Fill_Range (Choice, Unresolved_Copy (Choice));
            end if;
         end if;
      end Add_Iterated;

      function Unless_Covered (Filler : Optional_Tree) return Optional_Tree is
      --  Return an expression that evaluates Filler only if there is no other
      --  value for the component identified by @Index
         Covered : Optional_Tree := Null_Optional_Tree;
         Num_Positional : Natural := 0;

         procedure Add (Choice : Optional_Tree) is
         begin
            Covered :=
              (if Is_Null (Covered) then Choice
               else Binary.Make
                 (Operator => Binary.Combine_Op,
                  Left_Operand => Covered,
                  Right_Operand => Choice,
                  Source_Pos => Pos));
         end Add;
      begin
         for I in 1 .. Lists.Length (Operands) loop
            declare
               Opnd : constant Optional_Tree :=
                 Lists.Nth_Element (Operands, I);
            begin
               if Is_Others (Opnd) then
                  null;
               elsif Not_Null (Choices_Of (Opnd)) then
                  Add (Instances.Deep_Copy (Choices_Of (Opnd)));
               else
                  Num_Positional := Num_Positional + 1;
               end if;
            end;
         end loop;
         if Num_Positional > 0 then
            declare
               Img : constant String := Positive'Image (Num_Positional);
            begin
               Add (Interval
                 (Low_Bound,
                  Call
                    (Member (Sym, """nth_index""", From, Pos),
                     Lists.Make
                       ((Call (Member (Sym, """[]""", From, Pos),
                               Lists.Empty_List, Pos),
                         Low_Bound,
                         Id (Img (Img'First + 1 .. Img'Last), Pos))), Pos),
                  Pos));
            end;
         end if;
         if Is_Null (Covered) then
            return Filler;
         end if;
         return Conditional.Make
           (Source_Pos => Pos,
            Kind => Conditional.If_Expr,
            Cond => Membership (Id ("@Index", Pos), Covered, From, Pos),
            Then_Part => Id ("null", Pos),
            Else_Part => Filler);
      end Unless_Covered;

      function By_Iteration return Optional_Tree is
      --  Return an expression for an aggregate in which all associations have
      --  an iterator, RM 4.3.3 (20.2/6 to 20.5/6):
      --     (declare
      --         N@1 : Integer := 0;
      --         for X of C when F loop N@1 := N@1 + 1; end loop;
      --         A@1 : T := room for N@1 components;
      --         P@1 : Integer := 0;
      --         for X of C when F loop
      --            P@1 := P@1 + 1;
      --            component P@1 of A@1 := V;
      --         end loop;
      --      begin A@1)
         Prologue : Lists.List;
         Num_Checks : Natural := 0;
         Low : constant Optional_Tree :=
           (if Not_Null (Low_Bound) then Low_Bound
            else Bound_Or_Base (Index, "First", From, Pos));

         function Count return Optional_Tree is (Id ("N@1", Pos));
         function Place return Optional_Tree is (Id ("P@1", Pos));

         function Standard (Name : String) return Optional_Tree is
           (Selection.Make
              (Prefix => Id ("Standard", Pos), Selector => Id (Name, Pos)));

         function Position_Of (Mark, Value : Optional_Tree)
           return Optional_Tree is
           (Call
              (Property.Make
                 (Operand => Mark, Property_Id => Id ("@Pos", Pos),
                  Source_Pos => Pos),
               Lists.Make ((1 => Value)), Pos));

         function Is_Simple_Array (Name : Optional_Tree) return Boolean is
         --  Return True if the length of Name is the number of iterations
            Its_Type : constant Sym_Ptr := Extended_Type (Name, From);
         begin
            return Its_Type /= null and then Is_Array (Its_Type)
              and then Find (Its_Type, "Row") = null
              and then Is_Evaluated_Once (Name, From);
         end Is_Simple_Array;

         procedure Declare_Object
           (Name : String; Mark, Value : Optional_Tree;
            Is_Var : Boolean := True) is
         begin
            Lists.Append (Prologue, Obj_Decl.Make
              (Name => Identifier.Tree (Tree_Ptr_Of (Id (Name, Pos)).all),
               Is_Var => Is_Var,
               Is_Const => not Is_Var,
               Is_Ref => False,
               Is_Optional => False,
               Obj_Type => Mark,
               Obj_Value => Value));
         end Declare_Object;

         procedure Check (Test : Optional_Tree) is
         --  Raise Constraint_Error unless Test is True
         begin
            Num_Checks := Num_Checks + 1;
            Declare_Object
              ("Check@" & Num_Checks'Image (2 .. Num_Checks'Image'Last),
               Standard ("Boolean"), Require (Test, From, Pos),
               Is_Var => False);
         end Check;

         function Plus (Left, Right : Optional_Tree) return Optional_Tree is
           (Binary.Make (Binary.Plus_Op, Left, Right, Source_Pos => Pos));

         function Add (Object, Value : Optional_Tree) return Optional_Tree is
           (Assign_Stmt.Make
              (Assign_Operator => Assign_Stmt.Assign_Op,
               LHS => Object,
               RHS => Plus (Copy_Tree (Object), Value)));

         procedure Add_Loop
           (Loop_Tree : Optional_Tree; Statements : Optional_Tree) is
         --  Append a loop with the iterator and filter of Loop_Tree
            T : For_Loop_Construct.Tree renames
              For_Loop_Construct.Tree (Tree_Ptr_Of (Loop_Tree).all);
            Result : constant Optional_Tree := For_Loop_Construct.Make
              (Source_Pos => Pos,
               Kind => For_Loop_Construct.For_Loop_Statement,
               Iterators => T.Iterators,
               Filter => Lists.Empty_List,
               Loop_Body => Statements,
               Direction => Strings.Null_U_String,
               End_With_Values => Null_Optional_Tree,
               Check_Label => False,
               Label => Null_Optional_Tree);
         begin
            For_Loop_Construct.Tree (Tree_Ptr_Of (Result).all).Filter :=
              T.Filter;
            Lists.Append (Prologue, Result);
         end Add_Loop;
      begin
         Declare_Object ("N@1", Standard ("Integer"), Id ("0", Pos));
         for I in 1 .. Lists.Length (Operands) loop
            declare
               Opnd : constant Optional_Tree :=
                 Instances.Deep_Copy (Lists.Nth_Element (Operands, I));
               Iter : Iterator.Tree renames
                 Iterator.Tree (Tree_Ptr_Of (Iterator_Of (Opnd)).all);
            begin
               if Is_Null
                 (For_Loop_Construct.Tree (Tree_Ptr_Of (Opnd).all).Filter)
                 and then Is_Simple_Array (Iter.Obj_Value)
               then
                  Lists.Append (Prologue, Add
                    (Count,
                     Call
                       (Property.Make
                          (Operand => Iter.Obj_Value,
                           Property_Id => Id ("@Length", Pos),
                           Source_Pos => Pos),
                        Lists.Make ((1 => Id ("1", Pos))), Pos)));
               else
                  Add_Loop (Opnd, Add (Count, Id ("1", Pos)));
               end if;
            end;
         end loop;

         --  RM 4.3.3 (28)
         Check (Binary.Make
           (Binary.Or_Else_Op,
            Binary.Make
              (Binary.Equal_Op, Count, Id ("0", Pos), Source_Pos => Pos),
            Binary.Make
              (Binary.LEQ_Op,
               Plus
                 (Position_Of
                    (Reference_To (Index, From, Pos),
                     Instances.Deep_Copy (Low)),
                  Position_Of (Standard ("Integer"), Count)),
               Plus
                 (Position_Of
                    (Reference_To (Index, From, Pos),
                     Bound_Or_Base (Index, "Last", From, Pos)),
                  Id ("1", Pos)),
               Source_Pos => Pos),
            Source_Pos => Pos));
         Declare_Object
           ("A@1", Null_Optional_Tree,
            Call
              (Member (Sym, """allocate""", From, Pos),
               Lists.Make
                 ((Call
                     (Member (Sym, """[]""", From, Pos), Lists.Empty_List,
                      Pos),
                   Low, Position_Of (Standard ("Integer"), Count))), Pos));
         Declare_Object ("P@1", Standard ("Integer"), Id ("0", Pos));
         for I in 1 .. Lists.Length (Operands) loop
            declare
               Opnd : constant Optional_Tree :=
                 Instances.Deep_Copy (Lists.Nth_Element (Operands, I));
            begin
               Add_Loop
                 (Opnd,
                  Instances.Sequence (Lists.Make
                    ((Add (Place, Id ("1", Pos)),
                      Call
                        (Member
                           (Sym,
                            (if Has_Controlled_Part (Comp)
                             then """copy_to_nth""" else """set_nth"""),
                            From, Pos),
                         Lists.Make
                           ((Id ("A@1", Pos),
                             Position_Of (Standard ("Integer"), Place),
                             Value (For_Loop_Construct.Tree
                               (Tree_Ptr_Of (Opnd).all).Loop_Body,
                                Is_Copied => True))),
                         Pos)))));
            end;
         end loop;
         Check (Binary.Make
           (Binary.Equal_Op, Place, Count, Source_Pos => Pos));
         return For_Loop_Construct.Make_Declare
           (Prologue => Prologue, Value => Id ("A@1", Pos),
            Source_Pos => Pos);
      end By_Iteration;

      function Mentions
        (OT : Optional_Tree; Name : String) return Boolean is
      --  Return True if the expression OT uses Name
      begin
         if Is_Null (OT) then
            return False;
         elsif Tree_Ptr_Of (OT).all in Identifier.Tree then
            return To_Lower (Sym_Name (Identifier.Tree
              (Tree_Ptr_Of (OT).all))) = To_Lower (Name);
         elsif Tree_Ptr_Of (OT).all in Selection.Tree then
            return Mentions
              (Selection.Tree (Tree_Ptr_Of (OT).all).Prefix, Name);
         end if;
         return
           (for some I in 1 .. Trees.Num_Operands (Tree_Ptr_Of (OT).all) =>
              Mentions (Nth_Operand (Tree_Ptr_Of (OT).all, I), Name));
      end Mentions;

      procedure Check_Subaggregate
        (Item : Optional_Tree; Param : String; Rows : Sym_Ptr) is
      --  Check that the index parameter Param is not used in a choice of the
      --  subaggregate Item, whose type is Rows, RM 4.3.3 (19.1/6)
         Agg : constant Optional_Tree := Inside_Parentheses (Item);
      begin
         if Rows = null or else Is_Null (Agg)
           or else Tree_Ptr_Of (Agg).all not in Invocation.Tree
           or else Invocation.Tree (Tree_Ptr_Of (Agg).all).Kind not in
             Invocation.Class_Aggregate | Invocation.Container_Aggregate
         then
            return;
         end if;
         declare
            Items : constant Lists.List :=
              Invocation.Tree (Tree_Ptr_Of (Agg).all).Operands;
            Next : Optional_Tree;
         begin
            for I in 1 .. Lists.Length (Items) loop
               Next := Lists.Nth_Element (Items, I);
               if Is_Null (Next) then
                  null;
               elsif Mentions (Choices_Of (Next), Param) then
                  Fail ("The index parameter """ & Param & """ is not "
                        & "permitted in a choice of a subaggregate",
                        Choices_Of (Next));
               elsif Tree_Ptr_Of (Next).all in Reference.Tree then
                  Check_Subaggregate
                    (Reference.Tree (Tree_Ptr_Of (Next).all).Referent, Param,
                     Find (Rows, "Row"));
               elsif Is_Iterated (Next) then
                  if To_Lower (Param_Name (Next)) /= To_Lower (Param) then
                     Check_Subaggregate
                       (For_Loop_Construct.Tree
                          (Tree_Ptr_Of (Next).all).Loop_Body, Param,
                        Find (Rows, "Row"));
                  end if;
               else
                  Check_Subaggregate (Next, Param, Find (Rows, "Row"));
               end if;
            end loop;
         end;
      end Check_Subaggregate;

      Num_Iterators : Natural := 0;

      procedure Check_Associations is
         Choices : Lists.List;
         Has_Others : Boolean := False;
      begin
         for I in 1 .. Lists.Length (Operands) loop
            declare
               Opnd : constant Optional_Tree :=
                 Lists.Nth_Element (Operands, I);
            begin
               if Has_Iterator (Opnd) then
                  Num_Iterators := Num_Iterators + 1;
                  if Row /= null or else Dimension > 1 then
                     Fail ("An iterator is not permitted in an aggregate "
                           & "with several dimensions", Opnd);
                  end if;
               end if;
               if Is_Iterated (Opnd) then
                  Check_Iterated (Opnd);
                  Check_Subaggregate
                    (For_Loop_Construct.Tree
                       (Tree_Ptr_Of (Opnd).all).Loop_Body,
                     Param_Name (Opnd), Row);
               end if;
               if Is_Others (Opnd) then
                  Has_Others := True;
               elsif Not_Null (Choices_Of (Opnd))
                 and then not Has_Iterator (Opnd)
               then
                  Lists.Append (Choices, Choices_Of (Opnd));
               end if;
            end;
         end loop;
         if not Failed and then Num_Iterators = 0 then
            Check_Array_Choices (Choices, Has_Others, Index, From, Problem);
         end if;
         if Num_Iterators not in 0 | Lists.Length (Operands) then
            Fail ("Either all associations of an array aggregate must have "
                  & "an iterator, or none", Lists.Nth_Element (Operands, 1));
         end if;
      end Check_Associations;

      function Empty_Array return Optional_Tree is
      --  Return an empty array with the first value of the index subtype as
      --  its lower bound, RM 4.3.3 (26.1/5).  This raises Constraint_Error if
      --  that value has no predecessor.  The base range of "range -3 .. 3" is
      --  no wider than that, but its predecessors can be represented.
         Is_Signed : constant Boolean :=
           not Is_Modular (Index) and then Enumeration_Root (Index) = null;

         function Attribute (Name : String) return Optional_Tree is
           (Property.Make
              (Operand => Reference_To (Index, From, Pos),
               Property_Id => Id ("@" & Name, Pos),
               Source_Pos => Pos));

         function Empty return Optional_Tree is
           (Call
              (Member (Sym, """create""", From, Pos),
               Lists.Make
                 ((Interval
                     (Attribute ("First"),
                      Call (Attribute ("Pred"),
                            Lists.Make ((1 => Attribute ("First"))), Pos),
                      Pos),
                   Id ("null", Pos))), Pos));

         Has_Pred : constant Optional_Tree := Binary.Make
           (Binary.Greater_Op,
            (if Is_Signed
             then Call (Attribute ("Pos"),
                        Lists.Make ((1 => Attribute ("First"))), Pos)
             else Attribute ("First")),
            (if Is_Signed
             then Property.Make
               (Operand => Standard_Integer (Pos),
                Property_Id => Id ("@First", Pos), Source_Pos => Pos)
             else Attribute ("Base_First")),
            Source_Pos => Pos, Is_Predefined => True);
      begin
         --  The bounds of a literal can come from the target, which is not
         --  known here, so there is no exception for a literal.
         return Conditional.Make
           (Source_Pos => Pos,
            Kind => Conditional.If_Expr,
            Cond =>
              (if Is_Literal then Has_Pred else Require (Has_Pred, From, Pos)),
            Then_Part => Empty,
            Else_Part =>
              (if Is_Literal
               then Call
                 (Member (Sym, """[]""", From, Pos), Lists.Empty_List, Pos)
               else Empty));
      end Empty_Array;

   begin  --  Array_Aggregate
      Check_Associations;
      if Failed then
         return Null_Optional_Tree;
      elsif Num_Iterators > 0 then
         return By_Iteration;
      elsif Lists.Is_Empty (Operands) and then Index /= null
        and then Is_Null (Low_Bound)
      then
         return Empty_Array;
      end if;

      Result :=
        Call (Member (Sym, """[]""", From, Pos), Lists.Empty_List, Pos);

      --  "others" fills the whole array first
      for I in 1 .. Lists.Length (Operands) loop
         if Is_Others (Lists.Nth_Element (Operands, I)) then
            if Is_Null (Low_Bound) or else Is_Null (High_Bound) then
               return Null_Optional_Tree;
            end if;
            declare
               Opnd : constant Optional_Tree :=
                 Lists.Nth_Element (Operands, I);
               Filler : constant Optional_Tree :=
                 (if Is_Iterated (Opnd)
                  then Iterated_Value (Opnd)
                  else Value
                    (Reference.Tree (Tree_Ptr_Of (Opnd).all).Referent));
            begin
               Result :=
                 (if not Is_Iterated (Opnd)
                    and then Is_Evaluated_Once (Filler, From)
                  then Call
                    (Member (Sym, """create""", From, Pos),
                     Lists.Make
                       ((Interval (Low_Bound, High_Bound, Pos), Filler)), Pos)
                  else Fill
                    (Sym, Result, Low_Bound, High_Bound,
                     Unless_Covered (Filler), From, Pos));
            end;
         end if;
      end loop;

      for I in 1 .. Lists.Length (Operands) loop
         declare
            Opnd : constant Optional_Tree := Lists.Nth_Element (Operands, I);
         begin
            if Is_Others (Opnd) then
               null;
            elsif Tree_Ptr_Of (Opnd).all in Reference.Tree then
               declare
                  Ref : Reference.Tree renames
                    Reference.Tree (Tree_Ptr_Of (Opnd).all);
               begin
                  Add_Choice (Ref.Key, Value (Ref.Referent));
               end;
            elsif Is_Iterated (Opnd) then
               Add_Iterated (Choices_Of (Opnd), Opnd);
            else
               Num_Positional := Num_Positional + 1;
               declare
                  Low : Optional_Tree := Low_Bound;
                  Img : constant String := Positive'Image (Num_Positional);
               begin
                  if Is_Null (Low) then
                     Low := Bound_Or_Base (Index, "First", From, Pos);
                  end if;
                  Result := Call
                    (Member (Sym, "Put_Nth", From, Pos),
                     Lists.Make
                       ((Result, Low,
                         Id (Img (Img'First + 1 .. Img'Last), Pos),
                         Value (Opnd))), Pos);
               end;
            end if;
         end;
      end loop;

      return (if Has_Bounds then Result else Null_Optional_Tree);
   end Array_Aggregate;

   function Bound_Of_No_Row
     (Sym : Sym_Ptr; Attribute : String; Dimension : Positive;
      From : Region_Ptr; Pos : Position) return Optional_Tree is

      function Index_First return Optional_Tree is
        (Property.Make
           (Operand => Reference_To
              (Find (Row_Type (Sym, Dimension), "Index_1"), From, Pos),
            Property_Id => Id ("@First", Pos),
            Source_Pos => Pos));
   begin
      if Attribute = "@Length" then
         return Id ("0", Pos);
      elsif Attribute = "@First" then
         return Index_First;
      end if;
      return Call
        (Property.Make
           (Operand => Reference_To
              (Find (Row_Type (Sym, Dimension), "Index_1"), From, Pos),
            Property_Id => Id ("@Pred", Pos),
            Source_Pos => Pos),
         Lists.Make ((1 => Index_First)), Pos);
   end Bound_Of_No_Row;

   function In_Parentheses (OT : Optional_Tree) return Optional_Tree is
   begin
      if Is_Null (OT) or else Tree_Ptr_Of (OT).all not in Invocation.Tree then
         return OT;
      end if;
      declare
         T : Invocation.Tree renames Invocation.Tree (Tree_Ptr_Of (OT).all);
         Operands : Lists.List;
      begin
         if T.Kind /= Invocation.Container_Aggregate
           or else Is_Bracketed_Delta (T.Operands)
         then
            return OT;
         end if;
         for I in 1 .. Lists.Length (T.Operands) loop
            Lists.Append
              (Operands, Unresolved_Copy (Lists.Nth_Element (T.Operands, I)));
         end loop;
         declare
            Result : constant Optional_Tree := Invocation.Make
              (Kind => Invocation.Class_Aggregate,
               Prefix => T.Prefix,
               Operands => Operands,
               Source_Pos => T.Source_Pos);
         begin
            return (if Is_Aggregate (Result) then Result else OT);
            --  (X) is not an aggregate
         end;
      end;
   end In_Parentheses;

   function Is_Class_Wide (OT : Optional_Tree) return Boolean is
   --  Return True for T'Class
     (Tree_Ptr_Of (OT).all in Property.Tree
      and then Not_Null (Property.Tree (Tree_Ptr_Of (OT).all).Property_Id)
      and then Tree_Ptr_Of
        (Property.Tree (Tree_Ptr_Of (OT).all).Property_Id).all in
          Identifier.Tree
      and then Strings.To_String (Identifier.Tree (Tree_Ptr_Of
        (Property.Tree (Tree_Ptr_Of (OT).all).Property_Id).all).Str) =
          "@Class");

   function Has_Module
     (Sym : Sym_Ptr; Must_Be_Tagged : Boolean) return Boolean is
   --  Return True if Sym, or the type it is derived from or is a subtype of,
   --  has a module of the same name, which is that of a tagged type if
   --  Must_Be_Tagged is True.
      Next : Sym_Ptr := Sym;
      Module_Sym : Sym_Ptr;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Module_Sym := Lookup_In_Region (Next.Enclosing_Region, Next.Str);
         while Module_Sym /= null loop
            if Module_Sym.Kind = Module_Sym_Kind
              and then Module_Sym.Nested_Region /= null
              and then Is_Strict_Ada_Region (Module_Sym.Nested_Region)
              and then
                (not Must_Be_Tagged
                 or else
                   (Not_Null (Module_Sym.Definition)
                    and then Tree_Ptr_Of (Module_Sym.Definition).all in
                      Module.Tree
                    and then Module.Tree
                      (Tree_Ptr_Of (Module_Sym.Definition).all).Is_Tagged))
            then
               return True;
            end if;
            Module_Sym := Next_Homonym_In_Region (Module_Sym);
         end loop;
         Next := Parent (Next);
      end loop;
      return False;
   end Has_Module;

   function Is_Record (Sym : Sym_Ptr) return Boolean is
     (Has_Module (Sym, Must_Be_Tagged => False));

   function Is_Tagged (Sym : Sym_Ptr) return Boolean is
     (Has_Module (Sym, Must_Be_Tagged => True));

   procedure Check_Prefixed_Call
     (Object, Selector : Optional_Tree; From : Region_Ptr) is
      Sym : constant Sym_Ptr := Extended_Type (Object, From);
   begin
      if Sym /= null and then Sym.Kind = Type_Sym_Kind
        and then not Is_Tagged (Sym)
        and then Tree_Ptr_Of (Selector).all in Identifier.Tree
        and then Ada.Strings.Fixed.Index
          (Subtree_Image (Selector), "@") = 0
        and then not Source_Positions."="
          (Find_Source_Pos (Selector), Find_Source_Pos (Object))
        and then not Source_Positions."="
          (Find_Source_Pos (Selector), Source_Positions.Null_Source_Position)
        --  Otherwise the call was made here, as for user-defined indexing
        and then not Is_Concurrent_Operation
          (Selection.Make (Prefix => Object, Selector => Selector), From)
      then
         Ada_Issues.Log_Use ("AI22-0091-1", Find_Source_Pos (Selector));
      end if;
   end Check_Prefixed_Call;

   function Unqualified_Boolean (Value : Optional_Tree)
     return Optional_Tree is
   --  If Value is Standard.Boolean'(X), return X.  Otherwise return a null
   --  tree.
   begin
      if Tree_Ptr_Of (Value).all in Invocation.Tree then
         declare
            T : Invocation.Tree renames
              Invocation.Tree (Tree_Ptr_Of (Value).all);
         begin
            if Invocation."=" (T.Kind, Invocation.Class_Aggregate)
              and then Not_Null (T.Prefix)
              and then Subtree_Image (T.Prefix) = "Standard.Boolean"
            then
               return Lists.Nth_Element (T.Operands, 1);
            end if;
         end;
      end if;
      return Null_Optional_Tree;
   end Unqualified_Boolean;

   function Attribute_Of (Bound : Optional_Tree) return Optional_Tree is
   --  Return X'First for X'First, X'First (N), or T'(X'First), else null
     (if Is_Null (Bound) then Null_Optional_Tree
      elsif Tree_Ptr_Of (Bound).all in Property.Tree then Bound
      elsif Tree_Ptr_Of (Bound).all in Invocation.Tree
        and then Invocation."="
          (Invocation.Tree (Tree_Ptr_Of (Bound).all).Kind,
           Invocation.Class_Aggregate)
        and then Lists.Length
          (Invocation.Tree (Tree_Ptr_Of (Bound).all).Operands) = 1
      then Attribute_Of (Lists.Nth_Element
        (Invocation.Tree (Tree_Ptr_Of (Bound).all).Operands, 1))
      elsif Tree_Ptr_Of (Bound).all in Invocation.Tree
        and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Bound).all).Prefix)
        and then Tree_Ptr_Of (Invocation.Tree
          (Tree_Ptr_Of (Bound).all).Prefix).all in Property.Tree
      then Invocation.Tree (Tree_Ptr_Of (Bound).all).Prefix
      elsif Tree_Ptr_Of (Bound).all in Invocation.Tree
        and then Invocation."="
          (Invocation.Tree (Tree_Ptr_Of (Bound).all).Kind,
           Invocation.General_Invocation)
        and then Lists.Length
          (Invocation.Tree (Tree_Ptr_Of (Bound).all).Operands) = 1
      then Attribute_Of (Lists.Nth_Element
        (Invocation.Tree (Tree_Ptr_Of (Bound).all).Operands, 1))
      --  The conversion T (X'First), for the bounds of a new type
      else Null_Optional_Tree);

   function With_Statement (Statement, Decl : Optional_Tree) return Lists.List
     is (if Is_Null (Statement) then Lists.Make ((1 => Decl))
         else Lists.Make ((Decl, Statement)));

   function Object_Of_Range
     (Low, High : Optional_Tree; From : Region_Ptr) return Optional_Tree is
   --  The parser has replaced X'Range by X'First .. X'Last, so that both
   --  bounds have the same source position, unlike those of a range that is
   --  written like that.
      First : constant Optional_Tree := Attribute_Of (Low);
      Last  : constant Optional_Tree := Attribute_Of (High);

      function Is_Bound (Attribute : Optional_Tree; Name : String)
        return Boolean is
        (Tree_Ptr_Of (Property.Tree
           (Tree_Ptr_Of (Attribute).all).Property_Id).all in Identifier.Tree
         and then Sym_Name (Identifier.Tree (Tree_Ptr_Of (Property.Tree
           (Tree_Ptr_Of (Attribute).all).Property_Id).all)) = Name);
   begin
      if Is_Null (First) or else Is_Null (Last)
        or else not Is_Bound (First, "@First")
        or else not Is_Bound (Last, "@Last")
      then
         return Null_Optional_Tree;
      end if;
      declare
         Obj : constant Optional_Tree :=
           Property.Tree (Tree_Ptr_Of (First).all).Operand;
         Other : constant Optional_Tree :=
           Property.Tree (Tree_Ptr_Of (Last).all).Operand;
      begin
         return
           (if Not_Null (Obj) and then Not_Null (Other)
              and then PSC.Source_Positions."="
                (Find_Source_Pos (Obj), Find_Source_Pos (Other))
              and then not Is_Evaluated_Once (Obj, From)
            then Obj else Null_Optional_Tree);
      end;
   end Object_Of_Range;

   function Rename_In_Declare
     (Name : String; Obj, Value : Optional_Tree; Pos : Position;
      Statement : Optional_Tree := Null_Optional_Tree) return Optional_Tree is
     (For_Loop_Construct.Make_Declare
        (Prologue => With_Statement (Statement,
               Obj_Decl.Make
               (Name => Identifier.Tree (Tree_Ptr_Of (Id (Name, Pos)).all),
                Is_Var => False,
                Is_Const => False,
                Is_Ref => True,
                Is_Optional => False,
                Obj_Type => Null_Optional_Tree,
                Obj_Value => Unresolved_Copy (Obj))),
         Value => Value,
         Source_Pos => Pos));

   function Bound_Of_Object
     (Bound : Optional_Tree; Pos : Position) return Optional_Tree is
      Result : constant Optional_Tree := Unresolved_Copy (Bound);
   begin
      Property.Tree (Tree_Ptr_Of (Attribute_Of (Result)).all).Operand :=
        Id ("@Prefix", Pos);
      return Result;
   end Bound_Of_Object;

   function Range_Of_Object
     (Low, High : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree
   is
      Obj : constant Optional_Tree := Object_Of_Range (Low, High, From);
   begin
      return
        (if Is_Null (Obj) then Obj
         else Rename_In_Declare
           ("@Prefix", Obj,
            Interval
              (Bound_Of_Object (Low, Pos), Bound_Of_Object (High, Pos), Pos),
            Pos));
   end Range_Of_Object;

   function Membership
     (Value, Choices : Optional_Tree; From : Region_Ptr; Pos : Position;
      Ignore_Predicates : Boolean) return Optional_Tree;
   --  Like Membership below, but optionally test only the constraint and tag

   function Membership
     (Value, Choices : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
     (Membership (Value, Choices, From, Pos, Ignore_Predicates => False));

   function Membership
     (Value, Choices : Optional_Tree; From : Region_Ptr; Pos : Position;
      Ignore_Predicates : Boolean) return Optional_Tree is
      Sym : Sym_Ptr;
      Low, High : Optional_Tree;

      function Tag_Test (Type_Name : Optional_Tree) return Optional_Tree is
      --  Return a test of the tag of Value.  See Handle_Tag_Test.
        (Invocation.Make
           (Kind => Invocation.Type_Conversion,
            Prefix => Type_Name,
            Operands => Lists.Make ((1 => Value)),
            Source_Pos => Pos));
   begin
      if Tree_Ptr_Of (Choices).all in Binary.Tree
        and then Binary.Tree (Tree_Ptr_Of (Choices).all).Operator =
          Binary.Combine_Op
      then
         declare
            T : Binary.Tree renames
              Binary.Tree (Tree_Ptr_Of (Choices).all);
         begin
            return Binary.Make
              (Binary.Or_Else_Op,
               Membership (Value, T.Left_Operand, From, Pos),
               Membership (Copy_Tree (Value), T.Right_Operand, From, Pos),
               Source_Pos => Pos);
         end;
      elsif Is_Interval (Choices) then
         Low := Binary.Tree (Tree_Ptr_Of (Choices).all).Left_Operand;
         High := Binary.Tree (Tree_Ptr_Of (Choices).all).Right_Operand;
         if Not_Null (Object_Of_Range (Low, High, From)) then
            return Rename_In_Declare
              ("@Prefix", Object_Of_Range (Low, High, From),
               Membership
                 (Value,
                  Interval (Bound_Of_Object (Low, Pos),
                            Bound_Of_Object (High, Pos), Pos), From, Pos),
               Pos);
         end if;
         if Not_Null (Unqualified_Boolean (Low))
           and then Not_Null (Unqualified_Boolean (High))
           and then Is_Null (Unqualified_Boolean (Value))
           and then
             (Tree_Ptr_Of (Value).all not in Identifier.Tree
              or else Ada.Characters.Handling.To_Lower
                (Strings.To_String (Identifier.Tree
                   (Tree_Ptr_Of (Value).all).Str)) not in "true" | "false")
         then
            --  The parser has made them Standard.Boolean'(...), but Value
            --  determines their type
            Low := Unqualified_Boolean (Low);
            High := Unqualified_Boolean (High);
         end if;
      elsif Is_Class_Wide (Choices) then
         return Tag_Test
           (Qualifier.Qualify
              ((Qualifier.Is_Polymorphic => True, others => False),
               Property.Tree (Tree_Ptr_Of (Choices).all).Operand));
      else
         Sym := Type_Symbol (Choices, From);
         if Sym = null then
            return Binary.Make
              (Binary.Equal_Op, Value, Choices, Source_Pos => Pos,
               Is_Membership => True);
         elsif Has_Predicate (Sym) and then not Ignore_Predicates then
            return Binary.Make
              (Binary.And_Then_Op,
               Membership
                 (Value, Choices, From, Pos, Ignore_Predicates => True),
               Satisfies_Predicates (Value, Sym, From, Pos),
               Source_Pos => Pos);
         elsif Excludes_Null (Sym) then
            Low := Unary.Make
              (Operator => Unary.Not_Null_Op, Operand => Copy_Tree (Value));
            return
              (if Designated_Type (Sym) = null then Low
               else Binary.Make
                 (Binary.And_Then_Op, Low,
                  Access_Fits (Sym, Value, From, Pos), Source_Pos => Pos));
         end if;
         Get_Bounds (Sym, From, Pos, Low, High);
         if Is_Null (Low) and then Is_Null (High) then
            if Designated_Type (Sym) /= null then
               return Access_Fits (Sym, Value, From, Pos);
            elsif Has_Discriminants (Sym) and then Is_Constrained (Sym) then
               return Discriminant_Call
                 (Sym, "Matches",
                  Lists.Make ((Constraint_Object (Sym, From, Pos), Value)),
                  From, Pos, Convert_Operands => True);
            elsif Is_Record (Sym) then
               return Tag_Test (Choices);
            end if;
            if Is_Array (Sym) and then Find (Sym, "First_1") /= null then
               if Literal_Length (Value) >= 0 then
                  return Binary.Make
                    (Binary.Equal_Op,
                     Binary.Make
                       (Binary.Plus_Op,
                        Binary.Make
                          (Binary.Minus_Op,
                           Bound (Sym, "Last", 1, From, Pos),
                           Bound (Sym, "First", 1, From, Pos),
                           Source_Pos => Pos, Is_Predefined => True),
                        Id ("1", Pos),
                        Source_Pos => Pos, Is_Predefined => True),
                     Id
                       (Ada.Strings.Fixed.Trim
                          (Integer'Image (Literal_Length (Value)),
                           Ada.Strings.Both), Pos),
                     Source_Pos => Pos, Is_Predefined => True);
               end if;
               return Bounds_Match (Sym, Sym, Value, From, Pos);
            end if;
            return Standard_True (Pos);
         end if;
      end if;

      if Is_Null (High) then
         return Binary.Make
           (Binary.GEQ_Op, Value, Low, Source_Pos => Pos,
            Is_Predefined => True);
      end if;
      return Binary.Make
        (Binary.And_Then_Op,
         Binary.Make
           (Binary.GEQ_Op, Value, Low, Source_Pos => Pos,
            Is_Predefined => True),
         Binary.Make
           (Binary.LEQ_Op, Copy_Tree (Value), High, Source_Pos => Pos,
            Is_Predefined => True),
         Source_Pos => Pos);
   end Membership;

   function Membership_Of_Object
     (Value, Choices : Optional_Tree; From : Region_Ptr; Pos : Position;
      Is_Typed : Boolean := False) return Optional_Tree
   is
      function Type_Of (Choice : Optional_Tree) return Sym_Ptr is
      --  Return the first type that is named in Choice, or null
         Result : Sym_Ptr;
      begin
         if Is_Null (Choice) then
            return null;
         elsif Tree_Ptr_Of (Choice).all in Binary.Tree then
            Result := Type_Of
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand);
            return
              (if Result /= null then Result
               else Type_Of
                 (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand));
         elsif Tree_Ptr_Of (Choice).all in Invocation.Tree
           and then Not_Null
             (Invocation.Tree (Tree_Ptr_Of (Choice).all).Prefix)
         then
            return Type_Symbol
              (Invocation.Tree (Tree_Ptr_Of (Choice).all).Prefix, From);
         elsif Tree_Ptr_Of (Choice).all in Identifier.Tree | Selection.Tree
         then
            Result := Type_Symbol (Choice, From);
            return (if Result /= null then Result
                    else Subtype_Of (Choice, From));
         end if;
         return null;
      end Type_Of;

      Sym : constant Sym_Ptr := (if Is_Typed then Type_Of (Choices) else null);

      function Tested return Optional_Tree is (Id ("@Tested", Pos));

      function Uses_Value_Once return Boolean is
      --  Return True if there is just one choice, which is a value or the name
      --  of a tagged type
         Sym : Sym_Ptr;
      begin
         if Tree_Ptr_Of (Choices).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (Choices).all).Operator =
             Binary.Combine_Op
         then
            return False;
         elsif Is_Interval (Choices) then
            return False;
         elsif Is_Class_Wide (Choices) then
            return True;
         end if;
         Sym := Type_Symbol (Choices, From);
         return Sym = null
           or else (Is_Tagged (Sym) and then not Has_Predicate (Sym)
                    and then not Has_Discriminants (Sym));
      end Uses_Value_Once;
   begin
      if Is_Evaluated_Once (Value, From) or else Uses_Value_Once
        or else (Is_Typed and then Sym = null)
      then
         return Null_Optional_Tree;
      end if;
      return For_Loop_Construct.Make_Declare
        (Prologue => Lists.Make
           ((1 => Obj_Decl.Make
               (Name => Identifier.Tree (Tree_Ptr_Of (Tested).all),
                Is_Var => False,
                Is_Const => Is_Typed,
                Is_Ref => not Is_Typed,
                Is_Optional => False,
                Obj_Type =>
                  (if Is_Typed
                   then Reference_To (Declared_Type (Sym), From, Pos)
                   else Null_Optional_Tree),
                Obj_Value => Unresolved_Copy (Value)))),
         Value => Membership (Tested, Unresolved_Copy (Choices), From, Pos),
         Source_Pos => Pos);
   end Membership_Of_Object;

   function Qualified
     (Type_Name, Value : Optional_Tree; Pos : Position)
      return Optional_Tree is
     (Invocation.Make
        (Kind => Invocation.Class_Aggregate,
         Prefix => Type_Name,
         Operands => Lists.Make ((1 => Value)),
         Source_Pos => Pos));

   function Symbol_Type (Sym : Sym_Ptr) return Sym_Ptr is
   --  Return the symbol of the declared subtype of the object Sym
   begin
      if Sym = null or else Is_Null (Sym.Definition) then
         return null;
      end if;
      declare
         Def : Trees.Tree'Class renames Tree_Ptr_Of (Sym.Definition).all;
      begin
         if Def in Obj_Decl.Tree then
            if Is_Null (Obj_Decl.Tree (Def).Obj_Type)
              and then Obj_Decl.Tree (Def).Is_Ref
              and then Not_Null (Obj_Decl.Tree (Def).Obj_Value)
            then
               --  A renaming
               return Subtype_Of
                 (Obj_Decl.Tree (Def).Obj_Value, Sym.Enclosing_Region);
            end if;
            return Type_Symbol
              (Obj_Decl.Tree (Def).Obj_Type, Sym.Enclosing_Region);
         elsif Def in Param_Decl.Tree then
            return Type_Symbol
              (Param_Decl.Tree (Def).Param_Type, Sym.Enclosing_Region);
         elsif Def in Iterator.Tree
           and then Iterator."=" (Iterator.Tree (Def).Kind, Iterator.Each_Value)
         then
            --  for X of A loop
            declare
               Array_Type : constant Sym_Ptr := Subtype_Of
                 (Iterator.Tree (Def).Obj_Value, Sym.Enclosing_Region);
            begin
               return
                 (if Array_Type = null or else not Is_Array (Array_Type)
                  then null else Find (Array_Type, "Comp"));
            end;
         else
            return null;
         end if;
      end;
   end Symbol_Type;

   function Mark_Of_Object (Sym : Sym_Ptr) return Optional_Tree is
   --  Return the subtype in the declaration of the object, component or
   --  parameter Sym, or a null tree
     (if Sym = null or else Is_Null (Sym.Definition) then Null_Optional_Tree
      elsif Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
      then Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Type
      elsif Tree_Ptr_Of (Sym.Definition).all in Param_Decl.Tree
      then Param_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Param_Type
      else Null_Optional_Tree);

   function Checked_Component
     (Value : Optional_Tree; Comp : Sym_Ptr; From : Region_Ptr)
      return Optional_Tree is
     (Checked_For_Mark
        (Checked (Value, Symbol_Type (Comp), From), Mark_Of_Object (Comp),
         From));

   function Component (Rec : Sym_Ptr; Name : Optional_Tree)
     return Sym_Ptr is
   --  Return the symbol of the component of record type Rec
      Next : Sym_Ptr := Rec;
      Module, Result : Sym_Ptr;
   begin
      if Tree_Ptr_Of (Name).all not in Identifier.Tree then
         return null;
      end if;
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         --  The record is a module with the same name as the type
         Module := Lookup_In_Region (Next.Enclosing_Region, Next.Str);
         while Module /= null loop
            if Module.Kind = Module_Sym_Kind
              and then Module.Nested_Region /= null
            then
               Result := Lookup_In_Region
                 (Module.Nested_Region,
                  Identifier.Tree (Tree_Ptr_Of (Name).all).Str);
               if Result /= null and then Result.Kind /= Operation_Sym_Kind
               then
                  return Result;
               end if;
            end if;
            Module := Next_Homonym_In_Region (Module);
         end loop;
         Next := Parent (Next);
      end loop;
      return null;
   end Component;


   function Subtype_Of (Name : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
      Sym : Sym_Ptr;

      function Is_Dereference (T : Trees.Tree'Class) return Boolean is
      --  Return True for "deref" (P), which is what P.all has become
        (T in Invocation.Tree and then Not_Null (Invocation.Tree (T).Prefix)
         and then Tree_Ptr_Of (Invocation.Tree (T).Prefix).all in
           Identifier.Tree
         and then Strings.To_String (Identifier.Tree
           (Tree_Ptr_Of (Invocation.Tree (T).Prefix).all).Str) =
             """deref""");

      function Selected (Prefix, Selector : Optional_Tree) return Sym_Ptr is
         Prefix_Type : constant Sym_Ptr := Subtype_Of (Prefix, From);
      begin
         if Prefix_Type /= null then
            return Symbol_Type (Component (Prefix_Type, Selector));
         else
            --  Might be an object in a package
            return Symbol_Type (Name_Symbol (Name, From));
         end if;
      end Selected;
   begin
      if Is_Null (Name) then
         return null;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      begin
         if T in Identifier.Tree then
            return Symbol_Type
              (Lookup_In_Region_Chain (From, Identifier.Tree (T).Str));
         elsif T in Selection.Tree then
            return Selected
              (Selection.Tree (T).Prefix, Selection.Tree (T).Selector);
         elsif T in Qualified_Name.Tree then
            return Selected
              (Qualified_Name.Tree (T).Prefix, Qualified_Name.Tree (T).Id);
         elsif Is_Dereference (T) then
            Sym := Subtype_Of
              (Lists.Nth_Element (Invocation.Tree (T).Operands, 1), From);
            if Sym = null then
               --  Perhaps the result of a function
               declare
                  Value : constant Optional_Tree := Resolved_Tree
                    (Lists.Nth_Element (Invocation.Tree (T).Operands, 1));
               begin
                  if Not_Null (Value) and then Sem_Info (Value) /= null
                    and then Sem_Info (Value).all in
                      Operand_Semantic_Info'Class
                    and then Resolved_Type (Value) /= null
                  then
                     Sym := Resolved_Type (Value).Associated_Symbol;
                  end if;
               end;
            end if;
            return (if Sym = null then null else Designated_Type (Sym));
         elsif T in Invocation.Tree
           and then Invocation.Tree (T).Kind in Invocation.General_Invocation
             | Invocation.Container_Indexing | Invocation.Operation_Call
         then
            Sym := Subtype_Of (Invocation.Tree (T).Prefix, From);
            for I in 1 .. Lists.Length (Invocation.Tree (T).Operands) loop
               if Sym = null or else not Is_Array (Sym)
                 or else Is_Interval
                   (Lists.Nth_Element (Invocation.Tree (T).Operands, I))
                 or else Type_Symbol
                   (Lists.Nth_Element (Invocation.Tree (T).Operands, I),
                    From) /= null
               then
                  --  Not an indexed component
                  return null;
               end if;
               Sym :=
                 (if Find (Sym, "Row") /= null then Find (Sym, "Row")
                  else Find (Sym, "Comp"));
            end loop;
            return Sym;
         else
            return null;
         end if;
      end;
   end Subtype_Of;

   ------------------------------------------
   -- User-defined indexing and iteration --
   ------------------------------------------

   function Record_Parent (Sym : Sym_Ptr) return Sym_Ptr is
   --  Return the parent of a tagged type, or what defines another type
      Result : constant Sym_Ptr := Parent (Sym);
      Unit : Sym_Ptr;
   begin
      if Result /= null then
         return Result;
      end if;
      Unit := Lookup_In_Region (Sym.Enclosing_Region, Sym.Str);
      while Unit /= null loop
         if Unit.Kind = Module_Sym_Kind and then Not_Null (Unit.Definition)
           and then Tree_Ptr_Of (Unit.Definition).all in Module.Tree
         then
            declare
               Ext : constant Optional_Tree := Module.Tree
                 (Tree_Ptr_Of (Unit.Definition).all).Extends_Interface;
            begin
               return Type_Symbol
                 ((if Not_Null (Ext)
                     and then Tree_Ptr_Of (Ext).all in Param_Decl.Tree
                   then Param_Decl.Tree (Tree_Ptr_Of (Ext).all).Param_Type
                   else Ext), Sym.Enclosing_Region);
            end;
         end if;
         Unit := Next_Homonym_In_Region (Unit);
      end loop;
      return null;
   end Record_Parent;

   function Designated_By (Access_Def : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Return the symbol of the designated type if Access_Def is the tree
   --  for an access definition; see Access_To in ada_strict.y
      Def : constant Optional_Tree :=
        (if Is_Null (Access_Def) then Access_Def
         else Qualifier.Unqualified_Tree (Access_Def));
      Prefix : Optional_Tree;
   begin
      if Is_Null (Def) or else Tree_Ptr_Of (Def).all not in Qualified_Name.Tree
      then
         return null;
      end if;
      Prefix := Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Prefix;
      return
        (if Tree_Ptr_Of (Prefix).all not in Invocation.Tree
           or else Lists.Length (Invocation.Tree
             (Tree_Ptr_Of (Prefix).all).Operands) /= 1
         then null
         else Type_Symbol
           (Lists.Nth_Element (Invocation.Tree
              (Tree_Ptr_Of (Prefix).all).Operands, 1), From));
   end Designated_By;

   function Designated_Type (Sym : Sym_Ptr) return Sym_Ptr is
   --  Return the symbol of the designated type of access type Sym, or null
      Next : Sym_Ptr := Sym;
      Def : Optional_Tree;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Type_Decl.Tree;
         Def := Type_Decl.Tree
           (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
         if Is_Not_Null (Def) then
            Def := Qualifier.Unqualified_Tree (Def);
         end if;
         if Not_Null (Def)
           and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
           and then Tree_Ptr_Of (Qualified_Name.Tree
             (Tree_Ptr_Of (Def).all).Prefix).all in Invocation.Tree
         then
            return Designated_By (Def, Next.Enclosing_Region);
         end if;
         Next := Parent (Next);
      end loop;
      return null;
   end Designated_Type;

   function Inherited (Sym : Sym_Ptr; Suffix : String) return Sym_Ptr is
   --  Like Find, but look at the ancestors of tagged types as well
      Next : Sym_Ptr := Sym;
      Result : Sym_Ptr;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Result := Hidden (Next, Suffix);
         if Result /= null then
            return Result;
         end if;
         Next := Record_Parent (Next);
      end loop;
      return null;
   end Inherited;

   function Aspect_Name (Sym : Sym_Ptr; Aspect : String) return String is
   --  Return the name given for the aspect of type Sym, or ""
      Entity : constant Sym_Ptr :=
        (if Sym = null then null else Inherited (Sym, Aspect));
   begin
      if Entity = null then
         return "";
      end if;
      declare
         Str : constant String := Strings.To_String (Identifier.Tree
           (Tree_Ptr_Of (Obj_Decl.Tree
              (Tree_Ptr_Of (Entity.Definition).all).Obj_Value).all).Str);
      begin
         return Str (Str'First + 1 .. Str'Last - 1);
      end;
   end Aspect_Name;

   function Result_Type (Func : Sym_Ptr) return Sym_Ptr is
   --  Return the symbol of the result type, or null.  It is the root type if
   --  the result is class-wide.
      Next : Sym_Ptr := Func;
   begin
      while Next /= null loop
         if Next.Kind = Operation_Sym_Kind
           and then Tree_Ptr_Of (Next.Definition).all in Operation.Tree
         then
            declare
               Outputs : Lists.List renames Operation.Tree
                 (Tree_Ptr_Of (Next.Definition).all).Operation_Outputs;
               Mark : Optional_Tree;
            begin
               if Lists.Length (Outputs) = 1 then
                  Mark := Lists.Nth_Element (Outputs, 1);
                  if Tree_Ptr_Of (Mark).all in Param_Decl.Tree then
                     Mark := Param_Decl.Tree
                       (Tree_Ptr_Of (Mark).all).Param_Type;
                  end if;
                  if Not_Null (Mark) then
                     return Type_Symbol (Mark, Next.Enclosing_Region);
                  end if;
               end if;
            end;
         end if;
         Next := Next_Homonym_In_Region (Next);
      end loop;
      return null;
   end Result_Type;

   ---------------------------
   -- User-defined literals --
   ---------------------------

   function Max_Exponent return Rationals.Rational is
     (Rationals.Value ("20_000"));
   --  Larger exponents in named numbers are not evaluated at compile time

   function Aspect_Owner (Sym : Sym_Ptr; Aspect : String) return Sym_Ptr is
   --  Return type Sym, or the ancestor from which it inherits the aspect
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Hidden (Next, Aspect) /= null then
            return Next;
         end if;
         Next := Record_Parent (Next);
      end loop;
      return null;
   end Aspect_Owner;

   function Is_Exponent (Prefix : Optional_Tree) return Boolean is
     (Not_Null (Prefix)
      and then Tree_Ptr_Of (Prefix).all in Property.Tree
      and then Strings.To_String (Identifier.Tree
        (Tree_Ptr_Of (Property.Tree
           (Tree_Ptr_Of (Prefix).all).Property_Id).all).Str) = "@Pos");
   --  The parser puts Standard.Integer'Pos around the right operand of "**"

   function Has_Literal_Function
     (Sym : Sym_Ptr; Aspect : String; Num_Params : Positive;
      Is_Inherited : Boolean := True) return Boolean
   is
   --  Return True if type Sym, or the ancestor from which it inherits the
   --  aspect Integer_Literal, Real_Literal or String_Literal, has a function
   --  for it with the given number of parameters.  If Is_Inherited is False,
   --  then the function must be declared with Sym and return Sym.
      Name : constant String := Aspect_Name (Sym, Aspect);
      Owner, Func : Sym_Ptr;

      function Is_Same_Type (Left, Right : Sym_Ptr) return Boolean is
      --  The partial and the full view are different symbols
        (Left = Right
         or else
           (Left /= null and then Right /= null
            and then Sym_Name (Left) = Sym_Name (Right)
            and then Left.Enclosing_Region /= null
            and then Right.Enclosing_Region /= null
            and then Left.Enclosing_Region.Associated_Symbol =
              Right.Enclosing_Region.Associated_Symbol));

      function Has_Right_Profile (Op : Operation.Tree) return Boolean is
      begin
         if Lists.Length (Op.Operation_Inputs) /= Num_Params
           or else Lists.Length (Op.Operation_Outputs) /= 1
         then
            return False;
         end if;
         for I in 1 .. Num_Params loop
            declare
               Param : Trees.Tree'Class renames Tree_Ptr_Of
                 (Lists.Nth_Element (Op.Operation_Inputs, I)).all;
               Its_Type : Sym_Ptr;
            begin
               if Param not in Param_Decl.Tree
                 or else Is_Null (Param_Decl.Tree (Param).Param_Type)
               then
                  return False;
               end if;
               Its_Type := Type_Symbol
                 (Param_Decl.Tree (Param).Param_Type, Func.Enclosing_Region);
               if Its_Type = null
                 or else Sym_Name (Its_Type) /=
                   (if Aspect = "String_Literal" then "Wide_Wide_String"
                    else "String")
               then
                  return False;
               end if;
            end;
         end loop;
         declare
            Mark : Optional_Tree :=
              Lists.Nth_Element (Op.Operation_Outputs, 1);
         begin
            if Tree_Ptr_Of (Mark).all in Param_Decl.Tree then
               Mark := Param_Decl.Tree (Tree_Ptr_Of (Mark).all).Param_Type;
            end if;
            return Not_Null (Mark)
              and then Is_Same_Type
                (Declared_Type (Type_Symbol (Mark, Func.Enclosing_Region)),
                 Owner);
         end;
      end Has_Right_Profile;

   begin
      if Name = "" then
         return False;
      end if;
      Owner := (if Is_Inherited then Aspect_Owner (Sym, Aspect) else Sym);
      if Owner = null then
         return False;
      end if;
      Func := Lookup_In_Region
        (Owner.Enclosing_Region, Strings.String_Lookup (Name));
      Owner := Declared_Type (Owner);
      while Func /= null loop
         if Func.Kind = Operation_Sym_Kind
           and then Not_Null (Func.Definition)
           and then Tree_Ptr_Of (Func.Definition).all in Operation.Tree
           and then Has_Right_Profile
             (Operation.Tree (Tree_Ptr_Of (Func.Definition).all))
         then
            return True;
         end if;
         Func := Next_Homonym_In_Region (Func);
      end loop;
      return False;
   end Has_Literal_Function;

   function Is_Class_Wide_Subtype (Sym : Sym_Ptr) return Boolean is
      Next : Sym_Ptr := Sym;
      Defn : Optional_Tree;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Type_Decl.Tree;
         Defn := Type_Decl.Tree
           (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
         exit when Is_Null (Defn);
         if Is_Class_Wide (Defn)
           or else
             (Tree_Ptr_Of (Defn).all in Qualifier.Tree
              and then Qualifier.Tree (Tree_Ptr_Of (Defn).all).Qualifiers
                (Qualifier.Is_Polymorphic))
         then
            return True;
         end if;
         exit when Type_Symbol (Defn, Next.Enclosing_Region) = Next;
         Next := Type_Symbol (Defn, Next.Enclosing_Region);
      end loop;
      return False;
   end Is_Class_Wide_Subtype;

   function Is_Named_Number (Sym : Sym_Ptr) return Boolean is
     (Sym /= null and then Sym.Kind = Object_Sym_Kind
      and then Not_Null (Sym.Definition)
      and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
      and then Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Is_Const
      and then Is_Null
        (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Type)
      and then Not_Null
        (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value)
      and then Is_Strict_Ada_Region (Sym.Enclosing_Region));

   procedure Get_Number
     (OT : Optional_Tree; From : Region_Ptr; Value : out Rationals.Rational;
      Is_Real, Known : out Boolean) is
   --  Evaluate the static expression OT of a universal type exactly.  Known
   --  is False if it is not made of literals, named numbers and operators.
      use Rationals;
      T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
   begin
      Value := Zero;
      Is_Real := False;
      Known := False;
      if T in Identifier.Tree then
         declare
            Str : constant String :=
              Strings.To_String (Identifier.Tree (T).Str);
         begin
            if Str /= "" and then Str (Str'First) in '0' .. '9' | '-' then
               Value := Rationals.Value (Str);
               Is_Real := (for some C of Str => C = '.');
               Known := True;
               return;
            end if;
         end;
      end if;
      if T in Identifier.Tree | Selection.Tree then
         declare
            Sym : constant Sym_Ptr := Name_Symbol (OT, From);
         begin
            if Is_Named_Number (Sym) then
               Get_Number
                 (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value,
                  Sym.Enclosing_Region, Value, Is_Real, Known);
            end if;
         end;
      elsif T in Unary.Tree then
         if Is_Null (Unary.Tree (T).Operand) then
            return;
         end if;
         Get_Number (Unary.Tree (T).Operand, From, Value, Is_Real, Known);
         case Unary.Tree (T).Operator is
            when Unary.Plus_Op  => null;
            when Unary.Minus_Op => Value := -Value;
            when Unary.Abs_Op   => Value := abs Value;
            when others         => Known := False;
         end case;
      elsif T in Binary.Tree then
         declare
            Left, Right : Rational;
            Left_Real, Right_Real : Boolean;
            UI_Zero : constant Univ_Integer := Num (Zero);

            function Quotient return Rational is
              (To_Rational (Univ_Integers."/" (Num (Left), Num (Right))));
         begin
            if Binary.Tree (T).Operator not in Binary.Plus_Op
              | Binary.Minus_Op | Binary.Times_Op | Binary.Divide_Op
              | Binary.Mod_Op | Binary.Rem_Op | Binary.Power_Op
              or else Is_Null (Binary.Tree (T).Left_Operand)
              or else Is_Null (Binary.Tree (T).Right_Operand)
            then
               return;
            end if;
            Get_Number
              (Binary.Tree (T).Left_Operand, From, Left, Left_Real, Known);
            if not Known then
               return;
            end if;
            Get_Number
              (Binary.Tree (T).Right_Operand, From, Right, Right_Real, Known);
            if not Known then
               return;
            end if;
            Is_Real := Left_Real or Right_Real;
            if Left_Real /= Right_Real
              and then
                (Binary.Tree (T).Operator in Binary.Plus_Op | Binary.Minus_Op
                 or else (Binary.Tree (T).Operator = Binary.Divide_Op
                          and then Right_Real))
            then
               --  There is no such operator, RM 4.5.5 (21)
               Known := False;
               return;
            end if;
            case Binary.Tree (T).Operator is
               when Binary.Plus_Op  => Value := Left + Right;
               when Binary.Minus_Op => Value := Left - Right;
               when Binary.Times_Op => Value := Left * Right;
               when Binary.Divide_Op | Binary.Mod_Op | Binary.Rem_Op =>
                  if Univ_Integers."=" (Num (Right), UI_Zero) then
                     Known := False;
                  elsif Is_Real then
                     Value := Left / Right;
                     Known := Binary.Tree (T).Operator = Binary.Divide_Op;
                  elsif Binary.Tree (T).Operator = Binary.Divide_Op then
                     Value := Quotient;
                  elsif Binary.Tree (T).Operator = Binary.Rem_Op then
                     Value := To_Rational
                       (Univ_Integers."rem" (Num (Left), Num (Right)));
                  else
                     Value := To_Rational
                       (Univ_Integers."mod" (Num (Left), Num (Right)));
                  end if;
               when Binary.Power_Op =>
                  Is_Real := Left_Real;
                  if Right_Real or else abs Right > Max_Exponent
                    or else (Right < Zero
                             and then (not Is_Real or else Left = Zero))
                  then
                     Known := False;
                  else
                     Value := Left ** Integer
                       (Univ_Integers.From_Univ_Integer (Num (Right)));
                  end if;
               when others =>
                  Known := False;
            end case;
         end;
      elsif T in Invocation.Tree
        and then Lists.Length (Invocation.Tree (T).Operands) = 1
        and then
          (Invocation.Is_Parenthesized_Expression (OT)
           or else Is_Exponent (Invocation.Tree (T).Prefix))
      then
         Get_Number
           (Lists.Nth_Element (Invocation.Tree (T).Operands, 1), From, Value,
            Is_Real, Known);
      end if;
   exception
      when Constraint_Error | Invalid_Literal =>
         --  It is too large, or there is an error in a literal
         Known := False;
   end Get_Number;

   function Is_Too_Large (Value : Rationals.Rational) return Boolean is
     (Rationals.Is_Infinite
        (Rationals.To_Rational (Rationals.To_Real (Value))));

   function Real_Literal_For
     (Value : Rationals.Rational; Pos : Position) return Optional_Tree is
   --  Return a literal, perhaps with a minus sign, for the floating point
   --  number that is nearest to Value, or for the largest one
      use type Rationals.Rational;
      Nearest : constant Rationals.Rational :=
        (if Is_Too_Large (Value)
         then Rationals.To_Rational (Interpreter.Univ_Real'Last)
         else Rationals.To_Rational (Rationals.To_Real (abs Value)));
   begin
      return Identifier.Make
        ((if Value < Rationals.Zero then "-" else "")
         & Ada.Strings.Fixed.Trim
             (Rationals.Image (Nearest, Fore => 1, Aft => 16, Exp => 3),
              Ada.Strings.Both), Pos);
   end Real_Literal_For;

   function Boolean_Symbol (From : Region_Ptr) return Sym_Ptr;


   procedure Get_Real_Test
     (T : Binary.Tree; From : Region_Ptr; Value, Known : out Boolean) is
   --  Set Known if T is a relation or membership test for static real
   --  numbers.  Value is its result.
      use type Rationals.Rational;
      Left, Right, High : Rationals.Rational;
      Is_Real : Boolean;
      Choice : constant Optional_Tree := T.Right_Operand;
   begin
      Value := False;
      Known := False;
      if T.Operator not in Binary.Relational_Ops | Binary.In_Op
        | Binary.Not_In_Op
        or else Is_Null (T.Left_Operand) or else Is_Null (Choice)
      then
         return;
      end if;
      Get_Number (T.Left_Operand, From, Left, Is_Real, Known);
      if not Known or else not Is_Real then
         Known := False;
         return;
      end if;
      if T.Operator in Binary.In_Op | Binary.Not_In_Op
        and then Tree_Ptr_Of (Choice).all in Binary.Tree
        and then Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
          Binary.Closed_Interval_Op
      then
         Get_Number
           (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand, From, Right,
            Is_Real, Known);
         if Known and then Is_Real then
            Get_Number
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand, From,
               High, Is_Real, Known);
         end if;
         Known := Known and then Is_Real;
         Value := Known
           and then (Left >= Right and Left <= High) =
             (T.Operator = Binary.In_Op);
         return;
      end if;
      Get_Number (Choice, From, Right, Is_Real, Known);
      if not Known or else not Is_Real then
         Known := False;
         return;
      end if;
      case T.Operator is
         when Binary.Equal_Op | Binary.In_Op   => Value := Left = Right;
         when Binary.NEQ_Op | Binary.Not_In_Op => Value := Left /= Right;
         when Binary.Less_Op                   => Value := Left < Right;
         when Binary.LEQ_Op                    => Value := Left <= Right;
         when Binary.Greater_Op                => Value := Left > Right;
         when Binary.GEQ_Op                    => Value := Left >= Right;
         when others                           => Known := False;
      end case;
   end Get_Real_Test;

   function Folded
     (OT : Optional_Tree; From : Region_Ptr; Is_Number : Boolean)
      return Optional_Tree
   is
      use type Rationals.Rational;
      T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      Value, Divisor : Rationals.Rational;
      Is_Real, Known, Truth : Boolean;
   begin
      if T in Binary.Tree
        and then Binary.Tree (T).Operator in Binary.Relational_Ops
          | Binary.In_Op | Binary.Not_In_Op
      then
         Get_Real_Test (Binary.Tree (T), From, Truth, Known);
         return
           (if Known
            then Static_Literal
              (Boolean'Pos (Truth), Boolean_Symbol (From), From,
               Find_Source_Pos (OT))
            else Null_Optional_Tree);
      end if;

      Get_Number (OT, From, Value, Is_Real, Known);
      if Known and then Is_Real then
         if Is_Too_Large (Value) and then not Is_Number then
            Sem_Error
              (OT, "the value of this expression is too large for a floating "
               & "point number");
         end if;
         return Real_Literal_For (Value, Find_Source_Pos (OT));
      elsif T in Binary.Tree
        and then Binary.Tree (T).Operator = Binary.Divide_Op
      then
         Get_Number
           (Binary.Tree (T).Right_Operand, From, Divisor, Is_Real, Known);
         if Known and then Is_Real and then Divisor = Rationals.Zero then
            Get_Number
              (Binary.Tree (T).Left_Operand, From, Value, Is_Real, Known);
            if Known and then Is_Real then
               Sem_Error (OT, "division by zero in a static expression");
               return Real_Literal_For (Value, Find_Source_Pos (OT));
            end if;
         end if;
      end if;
      return Null_Optional_Tree;
   end Folded;

   function Is_Large_Number
     (OT : Optional_Tree; From : Region_Ptr) return Boolean
   is
      Value : Rationals.Rational;
      Is_Real, Known : Boolean;
   begin
      Get_Number (OT, From, Value, Is_Real, Known);
      return Known and then Is_Real and then Is_Too_Large (Value);
   end Is_Large_Number;

   function Is_Signed_Integer (Sym : Sym_Ptr) return Boolean;

   function Rounded
     (Operand : Optional_Tree; Target : Sym_Ptr; From : Region_Ptr)
      return Optional_Tree
   is
      Value : Rationals.Rational;
      Is_Real, Known : Boolean;
   begin
      if Is_Signed_Integer (Target) or else Is_Modular (Target) then
         Get_Number (Operand, From, Value, Is_Real, Known);
         if Known and then Is_Real then
            return Real_Literal_For
              (Rationals.To_Rational (Rationals.To_Integer (Value)),
               Find_Source_Pos (Operand));
         end if;
      end if;
      return Operand;
   end Rounded;

   function Is_Numeric (Sym : Sym_Ptr) return Boolean is
      Next : Sym_Ptr := Sym;
      Def : Optional_Tree;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if not Is_Strict_Ada_Region (Next.Enclosing_Region) then
            --  Package Standard is not in strict Ada
            return Sym_Name (Next) in
              "Integer" | "Natural" | "Positive" | "Long_Integer"
                | "Short_Integer" | "Long_Long_Integer" | "Float"
                | "Long_Float" | "Short_Float" | "Duration";
         end if;
         exit when Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Type_Decl.Tree;
         Def := Type_Decl.Tree
           (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
         if Not_Null (Def)
           and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
           and then Subtree_Image
             (Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Id) in
               "Integer" | "Modular" | "Float" | "Fixed"
           and then Tree_Ptr_Of (Qualified_Name.Tree
             (Tree_Ptr_Of (Def).all).Prefix).all in Invocation.Tree
         then
            return True;
         end if;
         Next := Parent (Next);
      end loop;
      return False;
   end Is_Numeric;

   procedure Check_Literal_Aspect
     (Hidden_Name : String; From : Region_Ptr; Pos : Position) is
      At_Sign : constant Natural :=
        Ada.Strings.Fixed.Index (Hidden_Name, "@", Ada.Strings.Backward);
      Aspect : constant String :=
        (if At_Sign = 0 then ""
         else Hidden_Name (At_Sign + 1 .. Hidden_Name'Last));
      Sym : Sym_Ptr;
      Comp : Sym_Ptr;
   begin
      if Aspect not in "Integer_Literal" | "Real_Literal" | "String_Literal"
      then
         return;
      end if;
      Sym := Type_Symbol
        (Id (Hidden_Name (Hidden_Name'First .. At_Sign - 1), Pos), From);
      if Sym = null then
         return;
      elsif Aspect = "String_Literal" then
         if Is_Array (Sym) and then not Has_Composite_Components (Sym) then
            Comp := Find (Sym, "Comp");
            if Comp /= null
              and then Sym_Name (Declared_Type (Comp)) in
                "Character" | "Wide_Character" | "Wide_Wide_Character"
            then
               Legality_Error
                 ("String_Literal cannot be specified for a string type", Pos);
               return;
            end if;
         end if;
      elsif Is_Numeric (Sym) then
         Legality_Error
           (Aspect & " cannot be specified for a numeric type", Pos);
         return;
      end if;
      if not Has_Literal_Function (Sym, Aspect, 1)
        and then not
          (Aspect = "Real_Literal" and then Has_Literal_Function
             (Sym, Aspect, 2))
      then
         Legality_Error
           (Aspect & " must denote a function with a parameter of type "
            & (if Aspect = "String_Literal" then "Wide_Wide_String"
               else "String")
            & " and result type " & Sym_Name (Sym), Pos);
      end if;
   end Check_Literal_Aspect;

   function User_Literal
     (Operand : Optional_Tree; Object, Sym : Sym_Ptr) return Optional_Tree
   is
      Pos : constant Position := Find_Source_Pos (Operand);

      function Argument (Str, Its_Type : String) return Optional_Tree is
        (Qualified
           (Selection.Make
              (Prefix => Id ("Standard", Pos), Selector => Id (Its_Type, Pos)),
            Id (Str, Pos), Pos));

      function Image (Val : Rationals.Univ_Integer) return Optional_Tree is
        (Argument ('"' & Univ_Integers.Image (Val) & '"', "String"));

      function Equivalent_Call (Aspect : String; Args : Lists.List)
        return Optional_Tree is
      --  Call the function of the type itself.  If there is none, then call
      --  that of the ancestor, and convert the result.
      --  The qualification chooses between overloaded functions.
         Result : constant Optional_Tree :=
           Call (Id (Aspect_Name (Sym, Aspect), Pos), Args, Pos);
         Its_Name : constant Optional_Tree := Id (Sym_Name (Sym), Pos);
      begin
         return
           (if Has_Literal_Function
              (Sym, Aspect, Lists.Length (Args), Is_Inherited => False)
            then Qualified (Its_Name, Result, Pos)
            else Invocation.Make
              (Kind => Invocation.General_Invocation,
               Prefix => Its_Name,
               Operands => Lists.Make
                 ((1 => Qualified
                    (Reference_To
                       (Aspect_Owner (Sym, Aspect), Sym.Enclosing_Region,
                        Pos),
                     Result, Pos))),
               Source_Pos => Pos));
      end Equivalent_Call;

      Str : constant String :=
        (if Tree_Ptr_Of (Operand).all in Identifier.Tree
         then Strings.To_String (Identifier.Tree
           (Tree_Ptr_Of (Operand).all).Str)
         else "");
   begin
      if Str /= "" and then Str (Str'First) in '0' .. '9' then
         declare
            Aspect : constant String :=
              (if (for some C of Str => C = '.') then "Real_Literal"
               else "Integer_Literal");
         begin
            return
              (if not Has_Literal_Function (Sym, Aspect, 1)
               then Null_Optional_Tree
               else Equivalent_Call
                 (Aspect, Lists.Make
                    ((1 => Argument
                       ('"' & Literal_Texts.Original_Text (Pos, Str) & '"',
                        "String")))));
         end;
      elsif Str'Length > 1 and then Str (Str'First) = '"' then
         return
           (if not Has_Literal_Function (Sym, "String_Literal", 1)
            then Null_Optional_Tree
            else Equivalent_Call
              ("String_Literal",
               Lists.Make ((1 => Argument (Str, "Wide_Wide_String")))));
      elsif Is_Named_Number (Object)
        and then (Has_Literal_Function (Sym, "Integer_Literal", 1)
                  or else Has_Literal_Function (Sym, "Real_Literal", 2))
      then
         declare
            Value : Rationals.Rational;
            Is_Real, Known : Boolean;
         begin
            Get_Number
              (Obj_Decl.Tree (Tree_Ptr_Of (Object.Definition).all).Obj_Value,
               Object.Enclosing_Region, Value, Is_Real, Known);
            if Known
              and then Has_Literal_Function
                (Sym, (if Is_Real then "Real_Literal" else "Integer_Literal"),
                 (if Is_Real then 2 else 1))
            then
               return
                 (if Is_Real then Equivalent_Call
                    ("Real_Literal", Lists.Make
                       ((Image (Rationals.Num (Value)),
                         Image (Rationals.Den (Value)))))
                  else Equivalent_Call
                    ("Integer_Literal",
                     Lists.Make ((1 => Image (Rationals.Num (Value))))));
            end if;
         end;
      end if;
      return Null_Optional_Tree;
   end User_Literal;

   function For_Call (Op : Sym_Ptr; Num_Args : Natural) return Sym_Ptr is
   --  Return a homonym of Op that is a function and can be called with that
   --  number of operands, or Op if there is none
      Next : Sym_Ptr := Op;

      function Is_Callable (Op : Sym_Ptr) return Boolean is
      begin
         if Op.Kind /= Operation_Sym_Kind or else Is_Null (Op.Definition)
           or else Tree_Ptr_Of (Op.Definition).all not in Operation.Tree
         then
            return False;
         end if;
         declare
            Def : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Op.Definition).all);
         begin
            return not Lists.Is_Empty (Def.Operation_Outputs)
              and then Lists.Length (Def.Operation_Inputs) >= Num_Args
              and then
                (for all I in Num_Args + 1 ..
                   Lists.Length (Def.Operation_Inputs) =>
                     Tree_Ptr_Of (Lists.Nth_Element
                       (Def.Operation_Inputs, I)).all in Param_Decl.Tree
                     and then Not_Null (Param_Decl.Tree
                       (Tree_Ptr_Of (Lists.Nth_Element
                          (Def.Operation_Inputs, I)).all).Param_Default));
         end;
      end Is_Callable;
   begin
      while Next /= null loop
         if Is_Callable (Next) then
            return Next;
         end if;
         Next := Next_Homonym_In_Region (Next);
      end loop;
      return Op;
   end For_Call;

   function Operation_Of (Sym : Sym_Ptr; Name : String) return Sym_Ptr is
   --  Return a primitive operation of type Sym, or another operation with
   --  the given name declared next to the type or to an ancestor of it
      Next : Sym_Ptr := Declared_Type (Sym);
      Result : Sym_Ptr;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Result := Lookup_In_Region
           (Next.Enclosing_Region, Strings.String_Lookup (Name));
         if Result /= null and then Result.Kind = Operation_Sym_Kind then
            return Result;
         end if;
         Next := Declared_Type (Record_Parent (Next));
      end loop;
      return null;
   end Operation_Of;

   function Has_User_Literals (Sym : Sym_Ptr) return Boolean is
     (Aspect_Name (Sym, "Integer_Literal") /= ""
        or else Aspect_Name (Sym, "Real_Literal") /= "");

   function Core_Call
     (Op_Name : String; Operands : Lists.List; Pos : Position)
      return Optional_Tree is
   --  Return a call of A2X.Core.Attributes.Op_Name
     (Call
        (Qualified_Name.Make
           (Prefix => Qualified_Name.Make
              (Prefix => Qualified_Name.Make
                 (Prefix => Id ("A2X", Pos), Id => Id ("Core", Pos)),
               Id => Id ("Attributes", Pos)),
            Id => Id (Op_Name, Pos)),
         Operands, Pos));

   function Not_Null_Value
     (Name : Optional_Tree; From : Region_Ptr) return Optional_Tree
   is
      Pos : constant Position := Find_Source_Pos (Name);

      function Checked (Object : Optional_Tree) return Optional_Tree is
        (Conditional.Make
           (Source_Pos => Pos,
            Kind => Conditional.If_Expr,
            Cond => Core_Call
              ("Access_Check",
               Lists.Make ((1 => Unary.Make
                 (Operator => Unary.Is_Null_Op,
                  Operand => Unresolved_Copy (Object)))), Pos),
            Then_Part => Unresolved_Copy (Object),
            Else_Part => Unresolved_Copy (Object)));

      Sym : constant Sym_Ptr :=
        (if Tree_Ptr_Of (Name).all in Invocation.Tree | Selection.Tree
         then Subtype_Of (Name, From) else null);
      Object : constant Optional_Tree := Id ("@Access", Pos);
   begin
      if Sym = null then
         return Checked (Name);
      end if;
      --  Evaluate the name only once
      return For_Loop_Construct.Make_Declare
        (Prologue => Lists.Make ((1 => Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Ptr_Of (Object).all),
            Is_Var => False,
            Is_Const => True,
            Is_Ref => False,
            Is_Optional => False,
            Obj_Type => Reference_To (Sym, From, Pos),
            Obj_Value => Unresolved_Copy (Name)))),
         Value => Checked (Object),
         Source_Pos => Pos);
   end Not_Null_Value;

   function Result_Of (Op : Operation.Tree; Region : Region_Ptr)
     return Sym_Ptr is
   --  Return the subtype of the result
     (if Lists.Length (Op.Operation_Outputs) /= 1 then null
      else Type_Symbol
        (Param_Type (Lists.Nth_Element (Op.Operation_Outputs, 1)), Region));

   function Result_Subtype (Func : Sym_Ptr) return Sym_Ptr is
     (if Is_Null (Func.Definition)
        or else Tree_Ptr_Of (Func.Definition).all not in Operation.Tree
      then null
      else Result_Of (Operation.Tree (Tree_Ptr_Of (Func.Definition).all),
                      Func.Enclosing_Region));

   function Value_Subtype (Name : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is

      function Result_Of_Function (Func : Sym_Ptr; Num_Args : Natural)
        return Sym_Ptr is
      --  Return the subtype of the result of Func, or of an overloaded one in
      --  the same region.  Return null if there are several possibilities.
         Next : Sym_Ptr := Func;
         Result, Its_Result : Sym_Ptr;
      begin
         while Next /= null loop
            if Next.Kind = Operation_Sym_Kind
              and then Not_Null (Next.Definition)
              and then Tree_Ptr_Of (Next.Definition).all in Operation.Tree
              and then Lists.Length (Operation.Tree
                (Tree_Ptr_Of (Next.Definition).all).Operation_Inputs) >=
                  Num_Args
            then
               Its_Result := Result_Of
                 (Operation.Tree (Tree_Ptr_Of (Next.Definition).all),
                  Next.Enclosing_Region);
               if Result /= null and then Its_Result /= null
                 and then not Have_Same_Type (Result, Its_Result)
               then
                  return null;
               elsif Its_Result /= null then
                  Result := Its_Result;
               end if;
            end if;
            Next := Next_Homonym_In_Region (Next);
         end loop;
         return Result;
      end Result_Of_Function;

      function Called (Prefix : Optional_Tree; Num_Args : Natural)
        return Sym_Ptr is
      --  Return the subtype of a call, a conversion or an indexed component
         Sym : Sym_Ptr := Name_Symbol (Prefix, From);
      begin
         if Sym /= null and then Sym.Kind = Operation_Sym_Kind then
            return Result_Of_Function (Sym, Num_Args);
         elsif Type_Symbol (Prefix, From) /= null then
            return Type_Symbol (Prefix, From);
         end if;
         Sym := Value_Subtype (Prefix, From);
         if Sym = null then
            return null;
         elsif Designated_Type (Sym) /= null then
            Sym := Designated_Type (Sym);
         end if;
         if Is_Array (Sym) then
            for I in 1 .. Num_Args loop
               Sym := (if Find (Sym, "Row") /= null then Find (Sym, "Row")
                       else Find (Sym, "Comp"));
               exit when Sym = null;
            end loop;
            return Sym;
         end if;
         Sym := Declared_Type (Sym);
         if Sym = null or else Is_Null (Sym.Definition)
           or else Tree_Ptr_Of (Sym.Definition).all not in Type_Decl.Tree
         then
            return null;
         end if;
         declare
            Def : constant Optional_Tree := Qualifier.Unqualified_Tree
              (Type_Decl.Tree
                 (Tree_Ptr_Of (Sym.Definition).all).Type_Definition);
         begin
            --  A call through an access-to-function value
            return (if Not_Null (Def)
                      and then Tree_Ptr_Of (Def).all in Operation.Tree
                    then Result_Of
                      (Operation.Tree (Tree_Ptr_Of (Def).all),
                       Sym.Enclosing_Region)
                    else null);
         end;
      end Called;

      Result : constant Sym_Ptr := Subtype_Of (Name, From);
   begin
      if Result /= null or else Is_Null (Name) then
         return Result;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
         Prefix_Type, Selected : Sym_Ptr;
      begin
         if T in Selection.Tree then
            Prefix_Type := Value_Subtype (Selection.Tree (T).Prefix, From);
            if Prefix_Type = null then
               --  Might be the name of a function without parameters
               Prefix_Type := Called (Selection.Tree (T).Prefix, 0);
            end if;
            if Prefix_Type /= null
              and then Designated_Type (Prefix_Type) /= null
            then
               Prefix_Type := Designated_Type (Prefix_Type);
            end if;
            Selected :=
              (if Prefix_Type = null then null
               else Component (Prefix_Type, Selection.Tree (T).Selector));
            return Symbol_Type (Selected);
         elsif T in Invocation.Tree
           and then Not_Null (Invocation.Tree (T).Prefix)
         then
            if Tree_Ptr_Of (Invocation.Tree (T).Prefix).all in Identifier.Tree
              and then Strings.To_String (Identifier.Tree
                (Tree_Ptr_Of (Invocation.Tree (T).Prefix).all).Str) =
                  """deref"""
            then
               declare
                  Ptr : constant Optional_Tree :=
                    Lists.Nth_Element (Invocation.Tree (T).Operands, 1);
               begin
                  Prefix_Type := Value_Subtype (Ptr, From);
                  if Prefix_Type = null then
                     Prefix_Type := Called (Ptr, 0);
                  end if;
                  return
                    (if Prefix_Type = null then null
                     elsif Designated_Type (Prefix_Type) /= null
                     then Designated_Type (Prefix_Type)
                     else Called (Ptr, 0));
               end;
            end if;
            return Called (Invocation.Tree (T).Prefix,
                           Lists.Length (Invocation.Tree (T).Operands));
         else
            return null;
         end if;
      end;
   end Value_Subtype;

   function Checked_Subprogram (Its_Type : Sym_Ptr) return Sym_Ptr is
   --  Return the subprogram that has the contracts of Its_Type, or null
      Base : constant Sym_Ptr :=
        (if Its_Type = null then null else Declared_Type (Its_Type));
   begin
      return (if Base = null then null else Hidden (Base, "Call"));
   end Checked_Subprogram;

   function Has_Checked_Call (Its_Type : Sym_Ptr) return Boolean is
     (Checked_Subprogram (Its_Type) /= null);

   function Checked_Call
     (Prefix : Optional_Tree; Operands : Lists.List; Its_Type : Sym_Ptr;
      From : Region_Ptr; Pos : Position) return Optional_Tree is
      Checked : constant Sym_Ptr := Checked_Subprogram (Its_Type);
      Args : Lists.List;
   begin
      if Checked = null then
         return Null_Optional_Tree;
      end if;
      Args := Lists.Make ((1 => Not_Null_Value (Prefix, From)));
      for I in 1 .. Lists.Length (Operands) loop
         Lists.Append (Args, Lists.Nth_Element (Operands, I));
      end loop;
      return Call (Reference_To (Checked, From, Pos), Args, Pos);
   end Checked_Call;

   function Num_Components (Sym : Sym_Ptr) return Natural;
   --  Return the number of components of a record type, or 0 for null

   function Image_Owner (Sym : Sym_Ptr) return Sym_Ptr is
   --  If the image of an object of type Sym is that of a type with a
   --  specified Put_Image, then return that type, else null.  It is Sym or
   --  a subtype of it, or the parent of an untagged type or null extension.
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Hidden (Next, "Put_Image") /= null then
            return Next;
         end if;
         if Parent (Next) /= null then
            Next := Parent (Next);
         elsif Num_Components (Record_Parent (Next)) = Num_Components (Next)
         then
            Next := Record_Parent (Next);
         else
            exit;
         end if;
      end loop;
      return null;
   end Image_Owner;

   function Image_Ancestor (Sym : Sym_Ptr) return Sym_Ptr is
   --  Return the nearest ancestor of type extension Sym with a specified
   --  Put_Image, or null
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Hidden (Next, "Put_Image") /= null then
            return Next;
         end if;
         Next := Record_Parent (Next);
      end loop;
      return null;
   end Image_Ancestor;

   function Num_Components (Sym : Sym_Ptr) return Natural is
      Result : Natural := 0;
   begin
      if Sym = null then
         return 0;
      end if;
      while Nth_Component (Sym, Result + 1) /= null loop
         Result := Result + 1;
      end loop;
      return Result;
   end Num_Components;

   function Converted
     (Operand : Optional_Tree; Sym, Target : Sym_Ptr; From : Region_Ptr;
      Pos : Position) return Optional_Tree is
   --  Return Operand, of type Sym, converted to Target, an ancestor
     (if Declared_Type (Sym) = Declared_Type (Target) then Operand
      else Call
        (Reference_To (Target, From, Pos),
         Lists.Make
           ((1 => (if Is_Aggregate (Operand)
                   then Qualified
                     (Reference_To (Sym, From, Pos), Operand, Pos)
                   else Operand))), Pos));

   function Image_Component (Object, Selector : Optional_Tree)
     return Optional_Tree is
   --  Return the given component of Object for use in an image, which shows
   --  the components of a private type even where they are not visible
   begin
      return Result : constant Optional_Tree := Selection.Make
        (Prefix => Unresolved_Copy (Object), Selector => Selector)
      do
         Tree_Ptr_Of (Result).Sees_Full_View := True;
      end return;
   end Image_Component;

   function Image_Call
     (Sym : Sym_Ptr; Operand : Optional_Tree; From : Region_Ptr;
      Pos : Position) return Optional_Tree
   is
   --  Return a call that returns what the user's Put_Image writes, or a call
   --  of the function given by the aspect Image_Function, for type Sym or an
   --  ancestor.  Return null if there is no such aspect.
      Owner : Sym_Ptr := (if Sym = null then null else Image_Owner (Sym));
      Name  : constant String :=
        (if Sym = null or else Owner /= null then ""
         else Aspect_Name (Sym, "Image_Function"));
      Func  : Sym_Ptr := null;
   begin
      if Owner /= null then
         Func := Hidden (Owner, "Image_Text");
      elsif Name /= "" then
         Owner := Aspect_Owner (Sym, "Image_Function");
         Func := Operation_Of (Owner, Name);
      end if;
      return
        (if Func = null then Null_Optional_Tree
         else Call
           (Reference_To (Func, From, Pos),
            Lists.Make ((1 => Converted (Operand, Sym, Owner, From, Pos))),
            Pos));
   end Image_Call;

   function With_Class_Object
     (Sym : Sym_Ptr; Operand, Value : Optional_Tree; From : Region_Ptr;
      Pos : Position) return Optional_Tree is
   --  Return Value, preceded by a declaration of @Class_Object : Sym'Class
     (For_Loop_Construct.Make_Declare
        (Prologue => Lists.Make
           ((1 => Obj_Decl.Make
               (Name => Identifier.Tree
                  (Tree_Ptr_Of (Id ("@Class_Object", Pos)).all),
                Is_Var => False,
                Is_Const => True,
                Is_Ref => False,
                Is_Optional => False,
                Obj_Type => Qualifier.Qualify
                  (Qualifiers =>
                     (Qualifier.Is_Polymorphic => True, others => False),
                   Operand => Reference_To (Sym, From, Pos)),
                Obj_Value => Unresolved_Copy (Operand)))),
         Value => Value,
         Source_Pos => Pos));

   function Class_Image_Text
     (Sym : Sym_Ptr; Operand : Optional_Tree; From : Region_Ptr;
      Pos : Position) return Optional_Tree
   is
      function Object return Optional_Tree is (Id ("@Class_Object", Pos));
   begin
      --  The object is needed twice, and might be of a specific type
      return With_Class_Object
        (Sym, Operand,
         Core_Call
           ("Class_Image",
            Lists.Make
              ((Tag_Attribute (Sym, Object, From, Pos),
                Call (Id ("@Class_Image", Pos),
                      Lists.Make ((1 => Object)), Pos))), Pos),
         From, Pos);
   end Class_Image_Text;

   function Class_Size
     (Sym : Sym_Ptr; Operand : Optional_Tree; From : Region_Ptr;
      Pos : Position) return Optional_Tree is
     (With_Class_Object
        (Sym, Operand,
         Call (Member (Sym, "@Class_Size", From, Pos),
               Lists.Make ((1 => Id ("@Class_Object", Pos))), Pos),
         From, Pos));

   function Class_Prefix (Name : Optional_Tree) return Optional_Tree is
     (if Tree_Ptr_Of (Name).all in Property.Tree
        and then Is_Class_Wide
          (Property.Tree (Tree_Ptr_Of (Name).all).Operand)
      then Property.Tree (Tree_Ptr_Of (Property.Tree
        (Tree_Ptr_Of (Name).all).Operand).all).Operand
      elsif Tree_Ptr_Of (Name).all in Property.Tree
        and then Tree_Ptr_Of
          (Property.Tree (Tree_Ptr_Of (Name).all).Operand).all in
             Qualifier.Tree
      then Qualifier.Unqualified_Tree
        (Property.Tree (Tree_Ptr_Of (Name).all).Operand)
      else Null_Optional_Tree);

   function Is_Conversion (OT : Optional_Tree; From : Region_Ptr)
     return Boolean;
   --  Return True if OT is a type conversion

   function Mod_Attribute
     (Name : Optional_Tree; Operands : Lists.List; From : Region_Ptr;
      Pos : Position;
      Is_Universal : not null access function (Value : Optional_Tree)
        return Boolean) return Optional_Tree
   is
      Sym : Sym_Ptr;
      Value : Optional_Tree;
   begin
      if Tree_Ptr_Of (Name).all not in Property.Tree
        or else Ada.Characters.Handling.To_Lower
          (Sym_Name (Identifier.Tree (Tree_Ptr_Of
             (Property.Tree (Tree_Ptr_Of (Name).all).Property_Id).all))) /=
               "@mod"
        or else Lists.Length (Operands) /= 1
      then
         return Null_Optional_Tree;
      end if;
      Sym := Type_Symbol
        (Property.Tree (Tree_Ptr_Of (Name).all).Operand, From);
      if Sym = null then
         return Null_Optional_Tree;
      end if;
      Value := Lists.Nth_Element (Operands, 1);
      if not Is_Universal (Value) or else Is_Conversion (Value, From)
      then
         --  The interpretation of a conversion can still be universal
         Value := Call
           (Id ("""to_univ""", Pos), Lists.Make ((1 => Value)), Pos);
      end if;
      return Call
        (Member (Sym, """from_univ""", From, Pos),
         Lists.Make
           ((1 => Core_Call
              ("Mod_Value",
               Lists.Make
                 ((Value, Property.Make
                     (Operand => Reference_To (Sym, From, Pos),
                      Property_Id => Id ("@Modulus", Pos),
                      Source_Pos => Pos))), Pos))), Pos);
   end Mod_Attribute;

   function Put_Image_Call
     (Name : Optional_Tree; Operands : Lists.List; From : Region_Ptr;
      Pos : Position) return Optional_Tree
   is
      Sym, Owner : Sym_Ptr;
   begin
      if Tree_Ptr_Of (Name).all not in Property.Tree
        or else To_Lower (Sym_Name (Identifier.Tree (Tree_Ptr_Of
          (Property.Tree (Tree_Ptr_Of (Name).all).Property_Id).all))) /=
            "@put_image"
        or else Lists.Length (Operands) /= 2
      then
         return Null_Optional_Tree;
      end if;
      if Not_Null (Class_Prefix (Name)) then
         Sym := Type_Symbol (Class_Prefix (Name), From);
         if Sym = null then
            return Null_Optional_Tree;
         end if;
         return Call
           (Selection.Make
              (Prefix => Lists.Nth_Element (Operands, 1),
               Selector => Id ("Wide_Wide_Put", Pos)),
            Lists.Make
              ((1 => Image_String
                  ("@Wide_Wide_Image",
                   Class_Image_Text
                     (Sym, Lists.Nth_Element (Operands, 2), From, Pos),
                   Pos))),
            Pos);
      end if;
      Sym := Type_Symbol
        (Property.Tree (Tree_Ptr_Of (Name).all).Operand, From);
      if Sym = null then
         return Null_Optional_Tree;
      end if;
      Owner := Image_Owner (Sym);
      if Owner /= null then
         return Call
           (Reference_To (Hidden (Owner, "Put_Image"), From, Pos),
            Lists.Make
              ((Lists.Nth_Element (Operands, 1),
                Converted
                  (Lists.Nth_Element (Operands, 2), Sym, Owner, From, Pos))),
            Pos);
      end if;
      return Call
        (Selection.Make
           (Prefix => Lists.Nth_Element (Operands, 1),
            Selector => Id ("Wide_Wide_Put", Pos)),
         Lists.Make
           ((1 => Image_String
               ("@Wide_Wide_Image",
                Image_Text
                  (Sym, Lists.Nth_Element (Operands, 2), From, Pos), Pos))),
         Pos);
   end Put_Image_Call;

   function Is_Access_To_Subprogram (Sym : Sym_Ptr) return Boolean is
      Its_Type : constant Sym_Ptr :=
        (if Sym = null then null else Declared_Type (Sym));
   begin
      return Its_Type /= null and then Not_Null (Its_Type.Definition)
        and then Tree_Ptr_Of (Its_Type.Definition).all in Type_Decl.Tree
        and then Not_Null (Type_Decl.Tree
          (Tree_Ptr_Of (Its_Type.Definition).all).Type_Definition)
        and then Tree_Ptr_Of (Type_Decl.Tree
          (Tree_Ptr_Of (Its_Type.Definition).all).Type_Definition).all in
            Operation.Tree;
   end Is_Access_To_Subprogram;

   function Is_Character_Type (Sym : Sym_Ptr) return Boolean is
   --  Return True if Sym has a character literal among its values
      Next     : Sym_Ptr := Sym;
      Literals : constant Lists.List := Literals_Of (Sym);
   begin
      for I in 1 .. Lists.Length (Literals) loop
         declare
            Str : constant String := Strings.To_String
              (Identifier.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Literals, I)).all).Str);
         begin
            if Str'Length > 2 and then Str (Str'First + 1) = ''' then
               return True;
            end if;
         end;
      end loop;
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if not Is_Strict_Ada_Region (Next.Enclosing_Region)
           and then Sym_Name (Next) in
             "Character" | "Wide_Character" | "Wide_Wide_Character"
         then
            return True;
         end if;
         Next := Parent (Next);
      end loop;
      return False;
   end Is_Character_Type;

   function Join (Left, Right : Optional_Tree; Pos : Position)
     return Optional_Tree is
     (if Is_Null (Left) then Right
      else Core_Call ("Join", Lists.Make ((Left, Right)), Pos));

   function String_Literal (Str : String; Pos : Position)
     return Optional_Tree is
     (Id ('"' & Str & '"', Pos));

   function Attribute_Of
     (Object : Optional_Tree; Attribute : String; Dimension : Positive;
      Pos : Position) return Optional_Tree is
   --  Return Object'Attribute (Dimension)
      Result : constant Optional_Tree := Property.Make
        (Operand => Unresolved_Copy (Object),
         Property_Id => Id ("@" & Attribute, Pos),
         Source_Pos => Pos);
   begin
      return
        (if Dimension = 1 then Result
         else Invocation.Make
           (Kind => Invocation.General_Invocation,
            Prefix => Result,
            Operands => Lists.Make
              ((1 => Id
                  (Ada.Strings.Fixed.Trim (Dimension'Image, Ada.Strings.Left),
                   Pos))),
            Source_Pos => Pos));
   end Attribute_Of;

   function Array_Text
     (Sym : Sym_Ptr; Object : Optional_Tree; From : Region_Ptr;
      Pos : Position; Level : Natural) return Optional_Tree is
   --  Return the image of an array.  Object is the name of an object.  The
   --  result sees the full view of its type, which might be private.
      Num_Dims : Positive := 1;
      Is_String : Boolean := False;
      Suffix   : constant String :=
        Ada.Strings.Fixed.Trim (Level'Image, Ada.Strings.Left);

      function Index_Type (Dimension : Positive) return Sym_Ptr is
        (Find (Row_Type (Sym, Dimension), "Index_1"));

      function Lambda (Param : String; Value : Optional_Tree)
        return Optional_Tree is
        (Operation.Make
           (Name => Null_Optional_Tree,
            Operation_Kind => Operation.Lambda_Operation,
            Operation_Inputs => Lists.Make
              ((1 => Param_Decl.Make
                  (Name => Id (Param, Pos),
                   Kind => Param_Decl.Default_Param,
                   Locking => Param_Decl.Not_Locked,
                   Is_Optional => False,
                   Param_Type => Null_Optional_Tree,
                   Param_Default => Null_Optional_Tree))),
            Operation_Outputs => Lists.Empty_List,
            Global_Read_List => Lists.Empty_List,
            Global_Update_List => Lists.Empty_List,
            Preconditions => Null_Optional_Tree,
            Postconditions => Null_Optional_Tree,
            Is_Abstract => False,
            Is_Optional => False,
            Is_Def => True,
            Statements => Value));

      function Is_Positional return Optional_Tree is
      --  RM 4.10(43): the bounds need not be given if the low bound in each
      --  dimension is that of the index subtype
         Result, Equal : Optional_Tree;
      begin
         for Dim in 1 .. Num_Dims loop
            Equal := Binary.Make
              (Operator => Binary.Equal_Op,
               Left_Operand => Attribute_Of (Object, "First", Dim, Pos),
               Right_Operand => Property.Make
                 (Operand => Reference_To (Index_Type (Dim), From, Pos),
                  Property_Id => Id ("@First", Pos),
                  Source_Pos => Pos),
               Source_Pos => Pos);
            Result :=
              (if Dim = 1 then Equal
               else Binary.Make
                 (Operator => Binary.And_Then_Op,
                  Left_Operand => Result,
                  Right_Operand => Equal,
                  Source_Pos => Pos));
         end loop;
         return Result;
      end Is_Positional;

      function Dimension_Text (Value : Optional_Tree; Dim : Positive)
        return Optional_Tree is
      --  Return the image of the rows of dimension Dim
         Its_Type : constant Sym_Ptr := Row_Type (Sym, Dim);
         Index    : constant String :=
           "@Index_" & Suffix & Character'Val (Character'Pos ('a') + Dim - 1);
         Comp     : constant String :=
           "@Comp_" & Suffix & Character'Val (Character'Pos ('a') + Dim - 1);
         Comp_Type : constant Sym_Ptr := Find (Its_Type, "Comp");
      begin
         return Call
           (Member (Its_Type, """array_image""", From, Pos),
            Lists.Make
              ((Value, Is_Positional,
                Id ((if Is_String then "#True" else "#False"), Pos),
                Lambda
                  (Index, Image_Text
                     (Index_Type (Dim), Id (Index, Pos), From, Pos)),
                Lambda
                  (Comp,
                   (if Dim < Num_Dims
                    then Dimension_Text (Id (Comp, Pos), Dim + 1)
                    elsif Comp_Type = null
                    then Property.Make
                      (Operand => Id (Comp, Pos),
                       Property_Id => Id ("@Image_Text", Pos),
                       Source_Pos => Pos)
                    else Image_Text
                      (Comp_Type, Id (Comp, Pos), From, Pos,
                       Level => Level + 1))))), Pos);
      end Dimension_Text;

      function Is_Empty return Optional_Tree is
         Result, Equal : Optional_Tree;
      begin
         for Dim in 1 .. Num_Dims loop
            Equal := Binary.Make
              (Operator => Binary.Equal_Op,
               Left_Operand => Attribute_Of (Object, "Length", Dim, Pos),
               Right_Operand => Id ("0", Pos),
               Source_Pos => Pos);
            Result :=
              (if Dim = 1 then Equal
               else Binary.Make
                 (Operator => Binary.Or_Else_Op,
                  Left_Operand => Result,
                  Right_Operand => Equal,
                  Source_Pos => Pos));
         end loop;
         return Result;
      end Is_Empty;

      function Null_Text (Dim : Positive) return Optional_Tree is
      --  RM 4.10(15): "[1 .. 0 => <>]"
        (Core_Call
           ("Null_Array_Image",
            Lists.Make
              ((Image_Text
                  (Index_Type (Dim), Attribute_Of (Object, "First", Dim, Pos),
                   From, Pos),
                Image_Text
                  (Index_Type (Dim), Attribute_Of (Object, "Last", Dim, Pos),
                   From, Pos),
                (if Dim = Num_Dims then String_Literal ("<>", Pos)
                 else Null_Text (Dim + 1)))), Pos));

      Text : Optional_Tree;
   begin
      while Num_Dims < 26 and then Find (Row_Type (Sym, Num_Dims), "Row") /=
        null
      loop
         Num_Dims := Num_Dims + 1;
      end loop;
      Is_String := Num_Dims = 1 and then Find (Sym, "Comp") /= null
        and then Is_Character_Type (Find (Sym, "Comp"));
      Text := Dimension_Text (Unresolved_Copy (Object), 1);
      Tree_Ptr_Of (Text).Sees_Full_View := True;
      if Is_String then
         return Text;
      end if;
      return Result : constant Optional_Tree := Conditional.Make
        (Source_Pos => Pos,
         Kind => Conditional.If_Expr,
         Cond => Is_Empty,
         Then_Part => Null_Text (1),
         Else_Part => Text)
      do
         Tree_Ptr_Of (Result).Sees_Full_View := True;
      end return;
   end Array_Text;

   function Presence_Test
     (Sym : Sym_Ptr; N : Positive; Object : Optional_Tree;
      From : Region_Ptr; Pos : Position) return Optional_Tree is
   --  Return the condition under which Object, of type Sym, has its Nth
   --  component, or null if it always has
      Comp : constant Sym_Ptr := Nth_Component (Sym, N);
      Init : constant Sym_Ptr :=
        (if Has_Discriminants (Sym) then Find (Sym, "Constrain") else null);
      Num_Discriminants : Natural := 0;
      Operands : Lists.List;
      Owner : Sym_Ptr := Sym;
   begin
      if Tree_Ptr_Of (Comp.Definition).all not in Obj_Decl.Tree
        or else Is_Null (Obj_Decl.Tree
          (Tree_Ptr_Of (Comp.Definition).all).Presence)
        or else Find (Sym, "Present") = null
      then
         return Null_Optional_Tree;
      end if;
      if Init /= null and then Not_Null (Init.Definition)
        and then Tree_Ptr_Of (Init.Definition).all in Operation.Tree
      then
         Num_Discriminants := Lists.Length (Operation.Tree
           (Tree_Ptr_Of (Init.Definition).all).Operation_Inputs);
      end if;
      for J in 1 .. Num_Discriminants loop
         Lists.Append
           (Operands, Image_Component
              (Object, Identifier.Make (Nth_Component (Sym, J).Str, Pos)));
      end loop;
      Lists.Append
        (Operands, Id
           (Ada.Strings.Fixed.Trim
              (Integer'Image (N - Num_Discriminants), Ada.Strings.Left),
            Pos));
      --  The function might be inherited by a derived type
      while Hidden (Owner, "Present") = null loop
         Owner := Parent (Owner);
      end loop;
      Lists.Append
        (Operands,
         Converted (Unresolved_Copy (Object), Sym, Owner, From, Pos));
      return Call
        (Reference_To (Find (Sym, "Present"), From, Pos), Operands, Pos);
   end Presence_Test;

   function Components_Text
     (Sym : Sym_Ptr; Object : Optional_Tree; From : Region_Ptr;
      Pos : Position; Level : Natural; First : Positive := 1)
      return Optional_Tree is
   --  Return ", A => 1, B => 2" for the components of a record, or null if
   --  it has none.  Omit those before the one with the index First.
      Result, Text, Is_Present : Optional_Tree;
      Comp : Sym_Ptr;

      function Selected (Comp : Sym_Ptr) return Optional_Tree is
        (Image_Component (Object, Identifier.Make (Comp.Str, Pos)));

      function Is_Internal (Comp : Sym_Ptr) return Boolean is
      --  Return True for the additional components of tasks and protected
      --  objects
        (for some C of Sym_Name (Comp) => C = '@');
   begin
      for I in First .. Integer'Last loop
         Comp := Nth_Component (Sym, I);
         exit when Comp = null;
         if Is_Internal (Comp) then
            goto Next_Component;
         end if;
         Text :=
           (if Symbol_Type (Comp) = null
            then Property.Make
              (Operand => Selected (Comp),
               Property_Id => Id ("@Image_Text", Pos),
               Source_Pos => Pos)
            else Image_Text
              (Symbol_Type (Comp), Selected (Comp), From, Pos,
               Level => Level));
         Text := Core_Call
           ("Component_Image",
            Lists.Make
              ((String_Literal
                  (Ada.Characters.Handling.To_Upper (Sym_Name (Comp)), Pos),
                Text)), Pos);
         Is_Present := Presence_Test (Sym, I, Object, From, Pos);
         if Not_Null (Is_Present) then
            Text := Conditional.Make
              (Source_Pos => Pos,
               Kind => Conditional.If_Expr,
               Cond => Is_Present,
               Then_Part => Text,
               Else_Part => String_Literal ("", Pos));
         end if;
         Result := Join (Result, Text, Pos);
         <<Next_Component>>
      end loop;
      return Result;
   end Components_Text;

   function Concurrent_Component (Sym : Sym_Ptr; Name : String)
     return Sym_Ptr is
   --  Return the component Name of a record that represents a task or
   --  protected object, or null.  See Declare_Concurrent in the parser.
      Comp : Sym_Ptr;
   begin
      for I in 1 .. Integer'Last loop
         Comp := Nth_Component (Sym, I);
         exit when Comp = null or else Sym_Name (Comp) = Name;
      end loop;
      return Comp;
   end Concurrent_Component;

   function Ends_With (Sym : Sym_Ptr; Suffix : String) return Boolean;

   function Protected_Image_Op (Sym : Sym_Ptr) return Sym_Ptr is
   --  Return the function that returns the image of a protected object.  The
   --  type of the single protected object X is X@Unit.
      Next   : Sym_Ptr := Sym;
      Suffix : constant String := "@Unit";
      Result : Sym_Ptr;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Result := Hidden (Next, "Op@image");
         if Result = null and then Ends_With (Next, Suffix) then
            Result := Lookup_In_Region
              (Next.Enclosing_Region, Strings.String_Lookup
                 (Sym_Name (Next)
                    (1 .. Sym_Name (Next)'Length - Suffix'Length)
                  & "@Op@image"));
         end if;
         if Result /= null then
            return Result;
         end if;
         Next := Parent (Next);
      end loop;
      return null;
   end Protected_Image_Op;

   function Is_Simple_Name (Name : Optional_Tree) return Boolean is
   --  Return True if Name can be evaluated several times
     (Tree_Ptr_Of (Name).all in Identifier.Tree
      or else
        (Tree_Ptr_Of (Name).all in Selection.Tree
         and then Is_Simple_Name
           (Selection.Tree (Tree_Ptr_Of (Name).all).Prefix)));

   function Image_Text
     (Sym : Sym_Ptr; Operand : Optional_Tree; From : Region_Ptr;
      Pos : Position; Is_Access : Boolean := False; Level : Natural := 0;
      Is_Unlocked : Boolean := False) return Optional_Tree
   is
      Result : Optional_Tree := Image_Call (Sym, Operand, From, Pos);
      Name   : constant String :=
        "@Object_" & Ada.Strings.Fixed.Trim (Level'Image, Ada.Strings.Left);
      Object : Optional_Tree := Operand;
      Ancestor : Sym_Ptr;
      Is_Bound : Boolean := False;
   begin
      if Sym /= null
        and then Sym_Name (Declared_Type (Sym)) = "Univ_String"
      then
         --  A component of a type of the library
         return Operand;
      end if;
      if Not_Null (Result) then
         return
           (if Image_Owner (Sym) /= null then Result
            else Core_Call ("Ada_Image", Lists.Make ((1 => Result)), Pos));
      elsif Is_Access then
         return Call
           (Id ("""access_image""", Pos), Lists.Make ((1 => Operand)), Pos);
      elsif Is_Access_To_Subprogram (Sym) then
         return Core_Call
           ("Subprogram_Image",
            Lists.Make
              ((1 => Unary.Make
                  (Operator => Unary.Is_Null_Op, Operand => Operand))), Pos);
      elsif Sym /= null and then not Is_Scalar (Sym)
        and then (Is_Array (Sym) or else Is_Record (Sym))
      then
         if not Is_Simple_Name (Operand)
           or else Name_Symbol (Operand, From) = null
           or else Name_Symbol (Operand, From).Kind = Operation_Sym_Kind
         then
            Is_Bound := Tree_Ptr_Of (Operand).all not in Identifier.Tree
              or else Sym_Name
                (Identifier.Tree (Tree_Ptr_Of (Operand).all)) (1) /= '@';
         end if;
         if Is_Bound then
            Object := Id (Name, Pos);
         end if;
         if Is_Array (Sym) then
            Result := Array_Text (Sym, Object, From, Pos, Level + 1);
         else
            if Concurrent_Component (Sym, "Lock@") /= null
              and then not Is_Unlocked
              and then Protected_Image_Op (Sym) /= null
            then
               return Call
                 (Reference_To (Protected_Image_Op (Sym), From, Pos),
                  Lists.Make ((1 => Operand)), Pos);
            end if;
            Ancestor := Image_Ancestor (Sym);
            Result := Components_Text
              (Sym, Object, From, Pos, Level + 1,
               First => Num_Components (Ancestor) + 1);
            Result :=
              (if Concurrent_Component (Sym, "Handle@") /= null
               then Core_Call
                 ("Task_Image",
                  Lists.Make
                    ((Image_Component (Object, Id ("Id@", Pos)),
                      (if Is_Null (Result) then String_Literal ("", Pos)
                       else Result))), Pos)
               elsif Concurrent_Component (Sym, "Lock@") /= null
               then Core_Call
                 ("Protected_Image",
                  Lists.Make
                    ((1 => (if Is_Null (Result) then String_Literal ("", Pos)
                            else Result))), Pos)
               elsif Ancestor /= null then Core_Call
                 ("Extension_Image",
                  Lists.Make
                    ((Image_Call (Ancestor,
                        Converted
                          (Unresolved_Copy (Object), Sym, Ancestor, From,
                           Pos), From, Pos),
                      Result)), Pos)
               elsif Is_Null (Result)
               then String_Literal ("(NULL RECORD)", Pos)
               else Core_Call
                 ("Record_Image", Lists.Make ((1 => Result)), Pos));
         end if;
         if Is_Bound then
            Result := For_Loop_Construct.Make_Declare
              (Prologue => Lists.Make
                 ((1 => Obj_Decl.Make
                     (Name => Identifier.Tree
                        (Tree_Ptr_Of (Id (Name, Pos)).all),
                      Is_Var => False,
                      Is_Const => True,
                      Is_Ref => Subtype_Of (Operand, From) /= null,
                      Is_Optional => False,
                      Obj_Type =>
                        (if Subtype_Of (Operand, From) /= null
                         then Null_Optional_Tree
                         else Reference_To (Sym, From, Pos)),
                      Obj_Value => Unresolved_Copy (Operand)))),
               Value => Result,
               Source_Pos => Pos);
         end if;
         return Result;
      end if;
      return Core_Call
        ("Ada_Image",
         Lists.Make
           ((1 =>
               (if Sym = null or else Sym.Enclosing_Region = null then
                  --  Use the operation of the module of its type
                  Call (Selection.Make (Operand, Id ("@Image", Pos)),
                        Lists.Empty_List, Pos)
                else Call
                  (Member
                     (Sym, (if Is_Real (Sym) then """ada_image"""
                            else "@Image"), From, Pos),
                   Lists.Make ((1 => Operand)), Pos)))), Pos);
   end Image_Text;

   function Is_Image_Attribute (Id_Str : String) return Boolean is
     (Ada.Characters.Handling.To_Lower (Id_Str) in
        "@image" | "@wide_image" | "@wide_wide_image" | "@image_text"
        | "@unlocked_text");
   --  X'Image_Text returns the image as a Univ_String.  X'Unlocked_Text is
   --  the same for a protected object without a protected action.

   function Image_String
     (Id_Str : String; Text : Optional_Tree; Pos : Position)
      return Optional_Tree
   is
      Attribute : constant String :=
        Ada.Characters.Handling.To_Lower (Id_Str);
   begin
      return
        (if Attribute in "@image_text" | "@unlocked_text" then Text
         else Call
           (Qualified_Name.Make
              (Prefix => Id ("Standard", Pos),
               Id => Id
                 ((if Attribute = "@image" then """string_image"""
                   elsif Attribute = "@wide_image" then """wide_image"""
                   else """wide_wide_image"""), Pos)),
            Lists.Make ((1 => Text)), Pos));
   end Image_String;

   function String_Of
     (Id_Str : String; Image : Optional_Tree; Pos : Position)
      return Optional_Tree
   is
      Attribute : constant String :=
        Ada.Characters.Handling.To_Lower (Id_Str);
   begin
      return Qualified
        (Qualified_Name.Make
           (Prefix => Id ("Standard", Pos),
            Id => Id
              ((if Attribute = "@image" then "String"
                elsif Attribute = "@wide_image" then "Wide_String"
                else "Wide_Wide_String"), Pos)),
         Image, Pos);
   end String_Of;

   function Is_Prefixed_Function
     (Name : Optional_Tree; From : Region_Ptr; Num_Params : Natural)
      return Boolean;
   --  Return True if Name is Object.Function, where some such function has
   --  Num_Params parameters in addition to Object

   function Is_Prefixed_Function
     (Name : Optional_Tree; From : Region_Ptr; Num_Params : Natural)
      return Boolean is
      Sym, Op : Sym_Ptr;
   begin
      if Tree_Ptr_Of (Name).all not in Selection.Tree
        or else Subtype_Of (Name, From) /= null
      then
         return False;
      end if;
      declare
         Sel : Selection.Tree renames
           Selection.Tree (Tree_Ptr_Of (Name).all);
      begin
         Sym := Extended_Type (Sel.Prefix, From);
         if Sym = null or else Component (Sym, Sel.Selector) /= null
           or else Tree_Ptr_Of (Sel.Selector).all not in Identifier.Tree
         then
            return False;
         end if;
         Op := Operation_Of
           (Sym, Strings.To_String
              (Identifier.Tree (Tree_Ptr_Of (Sel.Selector).all).Str));
      end;
      while Op /= null loop
         if Op.Kind = Operation_Sym_Kind
           and then Tree_Ptr_Of (Op.Definition).all in Operation.Tree
           and then Lists.Length (Operation.Tree
             (Tree_Ptr_Of (Op.Definition).all).Operation_Inputs)
               = Num_Params + 1
         then
            return True;
         end if;
         Op := Next_Homonym_In_Region (Op);
      end loop;
      return False;
   end Is_Prefixed_Function;

   function Is_Function_Call (Name : Optional_Tree; From : Region_Ptr)
     return Boolean;
   --  Return True if Name is a call on a function

   function Is_Function_Call (Name : Optional_Tree; From : Region_Ptr)
     return Boolean is
      T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      Prefix : constant Optional_Tree :=
        (if T in Invocation.Tree then Invocation.Tree (T).Prefix else Name);
      Sym : Sym_Ptr;
   begin
      if Is_Null (Prefix)
        or else Tree_Ptr_Of (Prefix).all not in
          Identifier.Tree | Selection.Tree
      then
         return False;
      elsif Tree_Ptr_Of (Prefix).all in Identifier.Tree
        and then Strings.To_String (Identifier.Tree
          (Tree_Ptr_Of (Prefix).all).Str) = """deref"""
      then
         return False;
      end if;
      Sym := Name_Symbol (Prefix, From);
      return (Sym /= null and then Sym.Kind = Operation_Sym_Kind)
        or else Is_Prefixed_Function
          (Prefix, From,
           (if T in Invocation.Tree
            then Lists.Length (Invocation.Tree (T).Operands) else 0));
   end Is_Function_Call;

   function Is_Slice (Name : Optional_Tree) return Boolean is
   --  Return True for X (Low .. High)
     (Tree_Ptr_Of (Name).all in Invocation.Tree
      and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix)
      and then Lists.Length
        (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands) = 1
      and then Is_Interval (Lists.Nth_Element
        (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands, 1)));

   function Designated_By_Object
     (Object : Optional_Tree; From : Region_Ptr) return Sym_Ptr is
   --  Return the designated type if Object is of an anonymous access type
      Sym : constant Sym_Ptr :=
        (if Tree_Ptr_Of (Object).all in Selection.Tree
         then Component
           (Extended_Type
              (Selection.Tree (Tree_Ptr_Of (Object).all).Prefix, From),
            Selection.Tree (Tree_Ptr_Of (Object).all).Selector)
         elsif Tree_Ptr_Of (Object).all in Identifier.Tree
         then Name_Symbol (Object, From)
         else null);
   begin
      if Sym = null or else Is_Null (Sym.Definition) then
         return null;
      elsif Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
        and then Is_Null (Obj_Decl.Tree
          (Tree_Ptr_Of (Sym.Definition).all).Obj_Type)
        and then Not_Null (Obj_Decl.Tree
          (Tree_Ptr_Of (Sym.Definition).all).Obj_Value)
        and then Tree_Ptr_Of (Obj_Decl.Tree
          (Tree_Ptr_Of (Sym.Definition).all).Obj_Value).all in Selection.Tree
      then
         --  A discriminant used in the body of a task or protected unit (see
         --  Add_Components)
         return Designated_By_Object
           (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value,
            Sym.Enclosing_Region);
      elsif Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree then
         return Designated_By
           (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Type,
            Sym.Enclosing_Region);
      elsif Tree_Ptr_Of (Sym.Definition).all in Param_Decl.Tree then
         return Designated_By
           (Param_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Param_Type,
            Sym.Enclosing_Region);
      else
         return null;
      end if;
   end Designated_By_Object;

   function Extended_Type (Name : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Like Subtype_Of, but handle function calls and user-defined indexing.
   --  Overloaded functions are assumed to have similar results, so this is
   --  only good for finding the aspects of the type.
      Result : Sym_Ptr;

      function Dereferenced (Sym : Sym_Ptr) return Sym_Ptr is
      --  If Sym is a reference type, then return the type of the element
         Discr : constant String := Aspect_Name (Sym, "Implicit_Dereference");
         Comp : Sym_Ptr;
      begin
         if Discr = "" then
            return Sym;
         end if;
         Comp := Component
           (Sym, Id (Discr, Source_Positions.Null_Source_Position));
         if Comp /= null and then Symbol_Type (Comp) = null
           and then Not_Null (Comp.Definition)
           and then Tree_Ptr_Of (Comp.Definition).all in Obj_Decl.Tree
         then
            --  It is of an anonymous access type
            return Designated_By
              (Obj_Decl.Tree (Tree_Ptr_Of (Comp.Definition).all).Obj_Type,
               Comp.Enclosing_Region);
         end if;
         return Designated_Type (Symbol_Type (Comp));
      end Dereferenced;
   begin
      if Is_Null (Name) then
         return null;
      elsif Is_Slice (Name) then
         Result := Extended_Type
           (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix, From);
         if Result /= null and then Is_Array (Result) then
            return Result;
         end if;
      end if;
      Result := Subtype_Of (Name, From);
      if Result /= null then
         return Result;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      begin
         if T in Identifier.Tree then
            return Result_Type (Name_Symbol (Name, From));
         elsif T in Property.Tree then
            --  X'Old and F'Result in a postcondition
            declare
               Attribute : constant String := Ada.Characters.Handling.To_Lower
                 (Subtree_Image (Property.Tree (T).Property_Id));
            begin
               return
                 (if Attribute = "@old"
                  then Extended_Type (Property.Tree (T).Operand, From)
                  elsif Attribute = "@result"
                  then Result_Type
                    (Name_Symbol (Property.Tree (T).Operand, From))
                  else null);
            end;
         elsif T in Selection.Tree then
            Result := Extended_Type (Selection.Tree (T).Prefix, From);
            if Result /= null and then Designated_Type (Result) /= null then
               --  P.Comp means P.all.Comp
               Result := Designated_Type (Result);
            end if;
            if Result = null then
               return Result_Type (Name_Symbol (Name, From));
            elsif Component (Result, Selection.Tree (T).Selector) /= null
            then
               return Symbol_Type
                 (Component (Result, Selection.Tree (T).Selector));
            elsif Tree_Ptr_Of (Selection.Tree (T).Selector).all in
              Identifier.Tree
            then
               return Result_Type (For_Call
                 (Operation_Of
                    (Result, Strings.To_String (Identifier.Tree (Tree_Ptr_Of
                       (Selection.Tree (T).Selector).all).Str)),
                  Num_Args => 1));
            end if;
         elsif T in Invocation.Tree
           and then Not_Null (Invocation.Tree (T).Prefix)
         then
            declare
               Prefix : constant Optional_Tree := Invocation.Tree (T).Prefix;
               Func : Sym_Ptr := Name_Symbol (Prefix, From);
            begin
               if Not_Null (Class_Mark (Prefix)) then
                  --  T'Class (X)
                  return Type_Symbol (Class_Mark (Prefix), From);
               elsif Tree_Ptr_Of (Prefix).all in Identifier.Tree
                 and then Strings.To_String (Identifier.Tree
                   (Tree_Ptr_Of (Prefix).all).Str) = """deref"""
               then
                  Result := Extended_Type
                    (Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                     From);
                  return
                    (if Result /= null then Designated_Type (Result)
                     else Designated_By_Object
                       (Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                        From));
               elsif Func /= null and then Func.Kind = Type_Sym_Kind then
                  return Func;  --  A type conversion
               elsif Func /= null and then Func.Kind = Operation_Sym_Kind then
                  return Dereferenced (Result_Type
                    (For_Call
                       (Func, Lists.Length (Invocation.Tree (T).Operands))));
               end if;
               Result := Extended_Type (Prefix, From);
               if Result = null then
                  return null;
               elsif Is_Prefixed_Function
                 (Prefix, From, Lists.Length (Invocation.Tree (T).Operands))
               then
                  return Dereferenced (Result_Type (For_Call
                    (Operation_Of
                       (Extended_Type
                          (Selection.Tree (Tree_Ptr_Of (Prefix).all).Prefix,
                           From),
                        Strings.To_String (Identifier.Tree (Tree_Ptr_Of
                          (Selection.Tree
                             (Tree_Ptr_Of (Prefix).all).Selector).all).Str)),
                     Lists.Length (Invocation.Tree (T).Operands) + 1)));
               elsif Is_Array (Result) then
                  return Find (Result, "Comp");
               elsif Aspect_Name (Result, "Constant_Indexing") /= "" then
                  Func := Operation_Of
                    (Result, Aspect_Name (Result, "Constant_Indexing"));
                  return Dereferenced (Result_Type (Func));
               elsif Aspect_Name (Result, "Variable_Indexing") /= "" then
                  Func := Operation_Of
                    (Result, Aspect_Name (Result, "Variable_Indexing"));
                  return Dereferenced (Result_Type (Func));
               else
                  return Dereferenced (Result);
                  --  Prefix is Object.Function
               end if;
            end;
         end if;
         return null;
      end;
   end Extended_Type;

   function Designates_Constant (Name : Optional_Tree; From : Region_Ptr)
     return Boolean is
   --  Return True if Name, which denotes an access value, is of an
   --  access-to-constant type
      T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;

      function Names_Constants (Access_Type : Optional_Tree) return Boolean is
        (Not_Null (Access_Type)
         and then Ada.Strings.Fixed.Index
           (Subtree_Image (Access_Type), "Access_Constant_Values") > 0);

      function Record_Type (Prefix : Optional_Tree) return Sym_Ptr is
      --  Return the type of Prefix.  Unlike Extended_Type, don't go on to the
      --  designated type if this is a call Obj.F (X) that returns a reference
      begin
         if Tree_Ptr_Of (Prefix).all in Invocation.Tree then
            declare
               Call : Invocation.Tree renames
                 Invocation.Tree (Tree_Ptr_Of (Prefix).all);
               Num_Args : constant Natural := Lists.Length (Call.Operands);
            begin
               if Not_Null (Call.Prefix)
                 and then Tree_Ptr_Of (Call.Prefix).all in Selection.Tree
                 and then Is_Prefixed_Function (Call.Prefix, From, Num_Args)
               then
                  return Result_Type (For_Call
                    (Operation_Of
                       (Extended_Type
                          (Selection.Tree
                             (Tree_Ptr_Of (Call.Prefix).all).Prefix, From),
                        Strings.To_String (Identifier.Tree (Tree_Ptr_Of
                          (Selection.Tree (Tree_Ptr_Of
                             (Call.Prefix).all).Selector).all).Str)),
                     Num_Args + 1));
               end if;
            end;
         end if;
         return Extended_Type (Prefix, From);
      end Record_Type;

      Sym, Named_Type : Sym_Ptr;
   begin
      if T in Selection.Tree then
         Sym := Component
           (Record_Type (Selection.Tree (T).Prefix),
            Selection.Tree (T).Selector);
      end if;
      if Sym = null and then T in Identifier.Tree | Selection.Tree then
         Sym := Name_Symbol (Name, From);
      end if;
      if Sym /= null and then Not_Null (Sym.Definition) then
         declare
            Def : Trees.Tree'Class renames Tree_Ptr_Of (Sym.Definition).all;
         begin
            if (Def in Obj_Decl.Tree
                and then Names_Constants (Obj_Decl.Tree (Def).Obj_Type))
              or else
                (Def in Param_Decl.Tree
                 and then Names_Constants (Param_Decl.Tree (Def).Param_Type))
            then
               return True;
            end if;
         end;
      end if;
      Named_Type :=
        (if Sym = null then Extended_Type (Name, From) else Symbol_Type (Sym));
      for I in 1 .. Max_Chain loop
         exit when Named_Type = null or else Is_Null (Named_Type.Definition)
           or else Tree_Ptr_Of (Named_Type.Definition).all not in
             Type_Decl.Tree;
         if Names_Constants (Type_Decl.Tree
           (Tree_Ptr_Of (Named_Type.Definition).all).Type_Definition)
         then
            return True;
         end if;
         Named_Type := Parent (Named_Type);
      end loop;
      return False;
   end Designates_Constant;

   function Is_Variable (Name : Optional_Tree; From : Region_Ptr)
     return Boolean is
   --  Return True if Name, which denotes an object, can be updated
      T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      Sym : Sym_Ptr;
   begin
      if Slice_Views.Find (Name, From) /= null then
         return True;
      elsif T in Identifier.Tree then
         Sym := Lookup_In_Region_Chain (From, Identifier.Tree (T).Str);
      elsif T in Selection.Tree then
         if Extended_Type (Selection.Tree (T).Prefix, From) /= null then
            return
              (if Designated_Type
                    (Extended_Type (Selection.Tree (T).Prefix, From)) /= null
               then not Designates_Constant (Selection.Tree (T).Prefix, From)
               --  P.Comp means P.all.Comp
               else Is_Variable (Selection.Tree (T).Prefix, From));
         end if;
         Sym := Name_Symbol (Name, From);
      elsif T in Invocation.Tree
        and then Not_Null (Invocation.Tree (T).Prefix)
      then
         declare
            Prefix : constant Optional_Tree := Invocation.Tree (T).Prefix;
         begin
            if Tree_Ptr_Of (Prefix).all in Identifier.Tree
              and then Strings.To_String (Identifier.Tree
                (Tree_Ptr_Of (Prefix).all).Str) = """deref"""
            then
               return not Designates_Constant
                 (Lists.Nth_Element (Invocation.Tree (T).Operands, 1), From);
            end if;
            Sym := Name_Symbol (Prefix, From);
            if Sym /= null and then Sym.Kind = Type_Sym_Kind then
               return Lists.Length (Invocation.Tree (T).Operands) = 1
                 and then Is_Variable
                   (Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                    From);
            end if;
            return (Sym = null or else Sym.Kind /= Operation_Sym_Kind)
              and then Extended_Type (Prefix, From) /= null
              and then Is_Variable (Prefix, From);
         end;
      end if;
      if Sym = null or else Is_Null (Sym.Definition) then
         return False;
      end if;
      declare
         Def : Trees.Tree'Class renames Tree_Ptr_Of (Sym.Definition).all;
      begin
         if Def in Obj_Decl.Tree then
            return not Obj_Decl.Tree (Def).Is_Const
              and then
                (not Obj_Decl.Tree (Def).Is_Ref
                 or else Is_Null (Obj_Decl.Tree (Def).Obj_Value)
                 or else Is_Variable
                   (Obj_Decl.Tree (Def).Obj_Value, Sym.Enclosing_Region));
         elsif Def in Param_Decl.Tree then
            return Param_Decl.Tree (Def).Kind in
              Param_Decl.Var_Param | Param_Decl.Ref_Var_Param
                | Param_Decl.Out_Param;
         else
            return Def in Iterator.Tree
              and then Iterator."="
                (Iterator.Tree (Def).Kind, Iterator.Each_Value)
              and then Is_Variable
                (Iterator.Tree (Def).Obj_Value, Sym.Enclosing_Region);
         end if;
      end;
   end Is_Variable;

   function Is_Named_Number
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
      Sym : Sym_Ptr;
   begin
      if Is_Null (Name)
        or else Tree_Ptr_Of (Name).all not in Identifier.Tree | Selection.Tree
      then
         return False;
      end if;
      Sym := Name_Symbol (Name, From);
      if Sym = null or else Is_Null (Sym.Definition)
        or else Tree_Ptr_Of (Sym.Definition).all not in Obj_Decl.Tree
        or else not Is_Strict_Ada_Region (Sym.Enclosing_Region)
        or else (for some C of Sym_Name (Sym) => C = '@')
      then
         return False;
      end if;
      declare
         Decl : Obj_Decl.Tree renames
           Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all);
      begin
         return Is_Null (Decl.Obj_Type) and then Not_Null (Decl.Obj_Value)
           and then
             (if Decl.Is_Ref
              then Is_Named_Number (Decl.Obj_Value, Sym.Enclosing_Region)
              else Decl.Is_Const and then not Decl.Is_Renamed_Value);
      end;
   end Is_Named_Number;

   function Is_Slice_Of_Variable
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
     (Is_Slice (Name)
      and then Is_Variable
        (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix, From));

   function Indexed_Container
     (Name : Optional_Tree; Operands : Lists.List;
      From : Region_Ptr; Want_Variable : Boolean; Pos : Position;
      Object : Optional_Tree := Null_Optional_Tree;
      View : Sym_Ptr := null) return Optional_Tree is
      Prefix_Sym : constant Sym_Ptr := Name_Symbol (Name, From);
      Sym : Sym_Ptr;
      Result : Optional_Tree;
   begin
      if Prefix_Sym /= null and then Is_Null (Object)
        and then Prefix_Sym.Kind in Operation_Sym_Kind | Type_Sym_Kind
          | Module_Sym_Kind
      then
         return Null_Optional_Tree;
      end if;
      Sym := (if View /= null then View else Extended_Type (Name, From));
      if Sym = null then
         return Null_Optional_Tree;
      end if;
      if Is_Null (Object)
        and then Tree_Ptr_Of (Name).all in Selection.Tree
        and then Subtype_Of (Name, From) = null
        and then Component
          (Extended_Type (Selection.Tree (Tree_Ptr_Of (Name).all).Prefix,
                          From),
           Selection.Tree (Tree_Ptr_Of (Name).all).Selector) = null
      then
         --  Object.Operation (...)
         return Null_Optional_Tree;
      end if;
      declare
         For_Constant : constant String :=
           Aspect_Name (Sym, "Constant_Indexing");
         For_Variable : constant String :=
           Aspect_Name (Sym, "Variable_Indexing");
         Func : constant String :=
           (if For_Variable /= ""
              and then (For_Constant = ""
                or else
                  (Want_Variable
                   and then Is_Variable
                     ((if Is_Null (Object) or else View /= null then Name
                       else Object), From)))
            then For_Variable else For_Constant);
         Element : Sym_Ptr;
      begin
         if Func = "" then
            return Null_Optional_Tree;
         end if;
         Result := Call
           (Selection.Make
              (Prefix => (if Is_Null (Object) then Name else Object),
               Selector => Id (Func, Pos)),
            Operands, Pos);
         Element := Result_Type (Operation_Of (Sym, Func));
         if Aspect_Name (Element, "Implicit_Dereference") /= "" then
            Result := Call
              (Id ("""deref""", Pos),
               Lists.Make
                 ((1 => Selection.Make
                     (Prefix => Result,
                      Selector => Id
                        (Aspect_Name (Element, "Implicit_Dereference"),
                         Pos)))), Pos);
         end if;
         return Result;
      end;
   end Indexed_Container;

   function Inherits_Operation
     (Mod_Sem : Module_Sem_Ptr; Str : Strings.U_String) return Boolean is
   --  Return True if the tagged type of Mod_Sem inherits an operation named
   --  Str that it does not override
      Sym : Sym_Ptr := Lookup_In_Region (Mod_Sem.Nested_Region, Str);
   begin
      while Sym /= null loop
         if Sym.Kind = Operation_Sym_Kind and then Sym.Sem_Info /= null
           and then Sym.Sem_Info.all in Operation_Semantic_Info
         then
            declare
               Op_Sem : Operation_Semantic_Info renames
                 Operation_Semantic_Info (Sym.Sem_Info.all);
            begin
               if Op_Sem.Overridden_By = null
                 and then Op_Sem.Originating_Module /= null
                 and then Op_Sem.Originating_Module.Associated_Symbol /=
                   Mod_Sem.Associated_Symbol
               then
                  return True;
               end if;
            end;
         end if;
         Sym := Next_Homonym_In_Region (Sym);
      end loop;
      return False;
   end Inherits_Operation;

   function Has_Operation
     (Mod_Sem : Module_Sem_Ptr; Str : Strings.U_String) return Boolean is
   --  Return True if the tagged type of Mod_Sem has a primitive operation
   --  named Str
      Sym : Sym_Ptr := Lookup_In_Region (Mod_Sem.Nested_Region, Str);
   begin
      while Sym /= null loop
         if Sym.Kind = Operation_Sym_Kind then
            return True;
         end if;
         Sym := Next_Homonym_In_Region (Sym);
      end loop;
      return False;
   end Has_Operation;

   function Is_Inherited_Operation
     (Name : Optional_Tree; From : Region_Ptr;
      Or_Primitive : Boolean := False) return Boolean is
      Pkg, Next : Sym_Ptr;
      Str : Strings.U_String;
   begin
      if Tree_Ptr_Of (Name).all not in Selection.Tree
        or else not Is_Expanded_Name (Name)
      then
         return False;
      end if;
      Next := Name_Symbol (Name, From);
      if Next /= null and then Next.Kind = Type_Sym_Kind then
         --  This is a type conversion
         return False;
      end if;
      declare
         T : Selection.Tree renames Selection.Tree (Tree_Ptr_Of (Name).all);
      begin
         Pkg := Name_Symbol (T.Prefix, From);
         Str := Identifier.Tree (Tree_Ptr_Of (T.Selector).all).Str;
      end;
      if Pkg = null or else Pkg.Nested_Region = null
        or else
          (Pkg.Kind /= Module_Sym_Kind
           and then
             (not Or_Primitive or else Pkg.Sem_Info = null
              or else Pkg.Sem_Info.all not in
                Composite_Stmt_Semantic_Info'Class))
      then
         return False;
      end if;
      for I in 1 .. Num_Symbols_In_Region (Pkg.Nested_Region) loop
         Next := Nth_Symbol_In_Region (Pkg.Nested_Region, I);
         if Next.Kind = Type_Sym_Kind and then Next.Sem_Info /= null
           and then Next.Sem_Info.all in Type_Semantic_Info
           and then Type_Sem_Ptr (Next.Sem_Info).Associated_Module /= null
         then
            declare
               Sem : constant Type_Sem_Ptr := Type_Sem_Ptr (Next.Sem_Info);
            begin
               if Sem.Associated_Module.Is_Tagged
                 and then
                   ((Or_Primitive and then Has_Operation (Sem.Associated_Module, Str))
                    or else
                      (Sem.Associated_Module.Parent_Module /= null
                       and then Inherits_Operation
                         (Sem.Associated_Module, Str)))
               then
                  return True;
               elsif not Sem.Associated_Module.Is_Tagged
                 and then Sem.U_Base_Type /= null
                 and then Sem.U_Base_Type.Parent_Type /= null
                 and then Sem.U_Base_Type.Parent_Type.Associated_Symbol /=
                   null
                 and then Is_Strict_Ada_Region
                   (Sem.U_Base_Type.Parent_Type.Associated_Symbol
                      .Enclosing_Region)
               then
                  return True;
               end if;
            end;
         end if;
      end loop;
      return False;
   end Is_Inherited_Operation;

   function Denotes_Package
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
      Sym : constant Sym_Ptr :=
        (if Is_Expanded_Name (Name) then Name_Symbol (Name, From) else null);
   begin
      return Sym /= null and then Sym.Kind = Module_Sym_Kind;
   end Denotes_Package;

   function Dereferenced_Reference
     (Name, Selector : Optional_Tree; From : Region_Ptr;
      Without_Parameters : Boolean := False)
      return Optional_Tree is
      Pos : constant Position := Find_Source_Pos (Name);
      Prefix : Optional_Tree;
      Func, Result : Sym_Ptr := null;
      Num_Implied : Natural := 0;
      --  1 for Object.Operation

      function Has_No_More_Parameters return Boolean is
      --  Return True if no homonym of Func has more than Num_Implied
      --  parameters
         Sym : Sym_Ptr := Func;
      begin
         while Sym /= null loop
            if Sym.Kind = Operation_Sym_Kind
              and then Tree_Ptr_Of (Sym.Definition).all in Operation.Tree
              and then Lists.Length (Operation.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Operation_Inputs) >
                  Num_Implied
            then
               return False;
            end if;
            Sym := Next_Homonym_In_Region (Sym);
         end loop;
         return True;
      end Has_No_More_Parameters;
   begin
      if Is_Null (Name) then
         return Null_Optional_Tree;
      elsif Tree_Ptr_Of (Name).all in Identifier.Tree | Selection.Tree then
         Result := Subtype_Of (Name, From);
         --  If null, this can be a call without parameters
         Prefix := Name;
      elsif Tree_Ptr_Of (Name).all in Invocation.Tree
        and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix)
      then
         Prefix := Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix;
      else
         return Null_Optional_Tree;
      end if;
      if Result = null then
         Func := Name_Symbol (Prefix, From);
         if Func = null and then Tree_Ptr_Of (Prefix).all in Selection.Tree
           and then Tree_Ptr_Of (Selection.Tree
             (Tree_Ptr_Of (Prefix).all).Selector).all in Identifier.Tree
         then
            --  Object.Operation (...)
            declare
               Selected : Selection.Tree renames
                 Selection.Tree (Tree_Ptr_Of (Prefix).all);
               Its_Type : constant Sym_Ptr :=
                 Extended_Type (Selected.Prefix, From);
            begin
               if Its_Type = null
                 or else Component (Its_Type, Selected.Selector) /= null
               then
                  return Null_Optional_Tree;
               end if;
               Func := Operation_Of
                 (Its_Type,
                  Strings.To_String (Identifier.Tree
                    (Tree_Ptr_Of (Selected.Selector).all).Str));
               Num_Implied := 1;
            end;
         end if;
         if Func = null or else Func.Kind /= Operation_Sym_Kind
           or else (Without_Parameters and then not Has_No_More_Parameters)
           or else (Tree_Ptr_Of (Name).all in Invocation.Tree
                    and then not Lists.Is_Empty
                      (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands)
                    and then Has_No_More_Parameters)
           --  F (I) means F.Discr.all (I)
         then
            return Null_Optional_Tree;
         end if;
         Result := Result_Type (Func);
      end if;
      if Aspect_Name (Result, "Implicit_Dereference") = ""
        or else
          (Not_Null (Selector) and then Component (Result, Selector) /= null)
      then
         return Null_Optional_Tree;
      end if;
      return Call
        (Id ("""deref""", Pos),
         Lists.Make
           ((1 => Selection.Make
               (Prefix => Name,
                Selector => Id
                  (Aspect_Name (Result, "Implicit_Dereference"), Pos)))),
         Pos);
   end Dereferenced_Reference;

   ---------------------------------
   -- Tasks and protected objects --
   ---------------------------------

   Unit_Suffix : constant String := "@Unit";
   --  The type of the single task or protected object T is T@Unit, but the
   --  names of the other hidden entities start with T

   function Unit_Name (Sym : Sym_Ptr) return String is
      Name : constant String := Sym_Name (Sym);
   begin
      return
        (if Name'Length > Unit_Suffix'Length
           and then Name (Name'Last - Unit_Suffix'Length + 1 .. Name'Last) =
             Unit_Suffix
         then Name (Name'First .. Name'Last - Unit_Suffix'Length)
         else Name);
   end Unit_Name;

   function Concurrent_Entity
     (Sym : Sym_Ptr; Suffix : String; Its_Type : out Sym_Ptr)
      return Sym_Ptr is
   --  Return the hidden entity of the task or protected type Sym, or null.
   --  Its_Type is the ancestor of Sym that it belongs to, if it is not Sym
   --  or a subtype.
      Next : Sym_Ptr := Sym;
      Result : Sym_Ptr;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null
           or else not Is_Strict_Ada_Region (Next.Enclosing_Region);
         Result := Lookup_In_Region
           (Next.Enclosing_Region,
            Strings.String_Lookup (Unit_Name (Next) & "@" & Suffix));
         if Result /= null then
            return Result;
         end if;
         if Record_Parent (Next) /= null
           and then Declared_Type (Next) /=
             Declared_Type (Record_Parent (Next))
         then
            Its_Type := Record_Parent (Next);
         end if;
         Next := Record_Parent (Next);
      end loop;
      return null;
   end Concurrent_Entity;

   function Concurrent_Call
     (Name : Optional_Tree; Operands : Lists.List;
      From : Region_Ptr; Pos : Position) return Optional_Tree
   is
      Selected : Optional_Tree := Name;
      Actuals  : Lists.List;
      Object   : Optional_Tree;
      Sym, Op, Ancestor : Sym_Ptr;

      procedure Add (List : Lists.List) is
      begin
         for I in 1 .. Lists.Length (List) loop
            Lists.Append (Actuals, Lists.Nth_Element (List, I));
         end loop;
      end Add;

      function Operation_Name (Selector : String) return String is
        (if Ada.Strings.Fixed.Head (Selector, 3) = "Op@"
         --  See Selected_Call in ada_strict.y
         then "Op@" & Ada.Characters.Handling.To_Lower
           (Selector (Selector'First + 3 .. Selector'Last - 7)) & "@Select"
         elsif (for some C of Selector => C = '@') then Selector
         else "Op@" & Ada.Characters.Handling.To_Lower (Selector));

      function Reference_To_All (Op : Sym_Ptr) return Optional_Tree is
      --  Return a name for Op and for those that are overloaded with it
         Result : constant Optional_Tree := Reference_To (Op, From, Pos);
         First : constant Sym_Ptr :=
           Lookup_In_Region (Op.Enclosing_Region, Op.Str);
         Pkg : constant Sym_Ptr := Op.Enclosing_Region.Associated_Symbol;
      begin
         if Tree_Ptr_Of (Result).all not in Identifier.Tree
           or else Strings."="
             (Identifier.Tree (Tree_Ptr_Of (Result).all).Str, Op.Str)
           or else First = null
           or else Next_Homonym_In_Region (First) = null
           or else Pkg = null or else Pkg.Kind = Operation_Sym_Kind
           --  A package within a subprogram is a block with a label
         then
            return Result;
         end if;
         --  Result is the name of just one of them
         return Selection.Make
           (Prefix => Reference_To (Pkg, From, Pos),
            Selector => Identifier.Make (Op.Str, Pos));
      end Reference_To_All;
   begin
      if Is_Null (Selected) then
         return Null_Optional_Tree;
      end if;
      if Tree_Ptr_Of (Selected).all in Invocation.Tree then
         Selected := Invocation.Tree (Tree_Ptr_Of (Selected).all).Prefix;
      end if;
      if Is_Null (Selected)
        or else Tree_Ptr_Of (Selected).all not in Selection.Tree
        or else Tree_Ptr_Of (Selection.Tree
          (Tree_Ptr_Of (Selected).all).Selector).all not in Identifier.Tree
      then
         return Null_Optional_Tree;
      end if;
      Object := Selection.Tree (Tree_Ptr_Of (Selected).all).Prefix;
      Sym := Extended_Type (Object, From);
      if Sym = null then
         --  Perhaps an access discriminant or parameter
         Sym := Designated_By_Object (Object, From);
         if Sym = null then
            return Null_Optional_Tree;
         end if;
         Object := Call
           (Id ("""deref""", Pos), Lists.Make ((1 => Object)), Pos);
      end if;
      declare
         Op_Name : constant String := Operation_Name
           (Strings.To_String (Identifier.Tree (Tree_Ptr_Of (Selection.Tree
             (Tree_Ptr_Of (Selected).all).Selector).all).Str));
      begin
         Op := Concurrent_Entity (Sym, Op_Name, Ancestor);
         if Op = null and then Designated_Type (Sym) /= null then
            Ancestor := null;
            Op := Concurrent_Entity
              (Designated_Type (Sym), Op_Name, Ancestor);
            Object := Call
              (Id ("""deref""", Pos), Lists.Make ((1 => Object)), Pos);
         end if;
      end;
      if Op = null then
         return Null_Optional_Tree;
      end if;
      if Ancestor /= null then
         Object := Call
           (Reference_To (Ancestor, From, Pos),
            Lists.Make ((1 => Object)), Pos);
      end if;
      Lists.Append (Actuals, Object);
      if Tree_Ptr_Of (Name).all in Invocation.Tree then
         Add (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands);
      end if;
      if Lists.Length (Actuals) = 1 and then not Lists.Is_Empty (Operands)
        and then Next_Homonym_In_Region (Op) = null
        and then Not_Null (Op.Definition)
        and then Tree_Ptr_Of (Op.Definition).all in Operation.Tree
        and then Lists.Length (Operation.Tree
          (Tree_Ptr_Of (Op.Definition).all).Operation_Inputs) = 1
      then
         --  Obj.Func (I) is (Obj.Func) (I)
         return Invocation.Make
           (Kind => Invocation.General_Invocation,
            Prefix => Call (Reference_To (Op, From, Pos), Actuals, Pos),
            Operands => Operands,
            Source_Pos => Pos);
      end if;
      Add (Operands);
      return Call (Reference_To_All (Op), Actuals, Pos);
   end Concurrent_Call;

   procedure Add_Parameters
     (Op : Sym_Ptr; First : Positive; Inputs, Args : in out Lists.List;
      Pos : Position) is
   --  Add parameters for a lambda expression that calls Op to Inputs, and
   --  their names to Args, starting with parameter First
      Op_Tree : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Op.Definition).all);
   begin
      for I in First .. Lists.Length (Op_Tree.Operation_Inputs) loop
         declare
            Input : Param_Decl.Tree renames Param_Decl.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Op_Tree.Operation_Inputs, I)).all);
            Param : constant String := "@Param" & Ada.Strings.Fixed.Trim
              (I'Image, Ada.Strings.Left);
         begin
            Lists.Append (Inputs, Param_Decl.Make
              (Name => Id (Param, Pos),
               Kind => Input.Kind,
               Locking => Param_Decl.Not_Locked,
               Is_Optional => False,
               Param_Type => Null_Optional_Tree,
               Param_Default => Null_Optional_Tree));
            Lists.Append (Args, Id (Param, Pos));
         end;
      end loop;
   end Add_Parameters;

   function Forwarder (Call : Optional_Tree; Inputs : Lists.List)
     return Optional_Tree is
   --  Return a lambda expression with the given parameters
     (Operation.Make
        (Name => Null_Optional_Tree,
         Operation_Kind => Operation.Lambda_Operation,
         Operation_Inputs => Inputs,
         Operation_Outputs => Lists.Empty_List,
         Global_Read_List => Lists.Empty_List,
         Global_Update_List => Lists.Empty_List,
         Preconditions => Null_Optional_Tree,
         Postconditions => Null_Optional_Tree,
         Is_Abstract => False,
         Is_Optional => False,
         Is_Def => True,
         Statements => Call));

   function Inherited_Access
     (Name : Optional_Tree; From : Region_Ptr) return Optional_Tree
   is
      T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      Pos : constant Position := Find_Source_Pos (Name);
      Op, Pkg : Sym_Ptr;
      Region : Region_Ptr := From;
      Inputs, Args : Lists.List;

      function Inherited_In (Region : Region_Ptr; Op_Name : String)
        return Sym_Ptr is
      --  Return the operation that a type extension in Region inherits
         Result : Sym_Ptr;
      begin
         for I in 1 .. Num_Symbols_In_Region (Region) loop
            declare
               Sym : constant Sym_Ptr := Nth_Symbol_In_Region (Region, I);
            begin
               if Sym.Kind = Type_Sym_Kind and then Is_Tagged (Sym)
                 and then Record_Parent (Sym) /= null
                 and then Record_Parent (Sym).Kind = Type_Sym_Kind
               then
                  for Index in 1 .. 5 loop
                     Result := Primitive_Named (Op_Name, Sym, Index, Index);
                     if Result /= null then
                        return Result;
                     end if;
                  end loop;
               end if;
            end;
         end loop;
         return null;
      end Inherited_In;
   begin
      if T in Identifier.Tree then
         while Region /= null and then Op = null loop
            Op := Inherited_In
              (Region, Strings.To_String (Identifier.Tree (T).Str));
            Region := Region.Enclosing_Region;
         end loop;
      elsif T in Selection.Tree and then Is_Expanded_Name (Name) then
         Pkg := Name_Symbol (Selection.Tree (T).Prefix, From);
         if Pkg /= null and then Pkg.Kind = Module_Sym_Kind
           and then Pkg.Nested_Region /= null
         then
            Op := Inherited_In
              (Pkg.Nested_Region, Strings.To_String (Identifier.Tree
                 (Tree_Ptr_Of (Selection.Tree (T).Selector).all).Str));
         end if;
      end if;
      if Op = null then
         return Null_Optional_Tree;
      end if;
      Add_Parameters (Op, 1, Inputs, Args, Pos);
      return Forwarder (Call (Unresolved_Copy (Name), Args, Pos), Inputs);
   end Inherited_Access;

   function Protected_Access
     (Name : Optional_Tree; From : Region_Ptr) return Optional_Tree is
      Pos : constant Position := Find_Source_Pos (Name);

      function Frame_Of (Region : Region_Ptr) return Region_Ptr is
      --  Return the region of the innermost subprogram around Region, or null
      --  at library level
         Next : Region_Ptr := Region;
      begin
         while Next /= null
           and then (Next.Associated_Symbol = null
                     or else Next.Associated_Symbol.Kind /=
                       Operation_Sym_Kind)
         loop
            Next := Next.Enclosing_Region;
         end loop;
         return Next;
      end Frame_Of;

      At_Library_Level : Boolean := False;
      --  True if the object, or the one it is part of, or whose value
      --  designates it, is declared at library level; set by Is_Fixed

      function Is_Fixed (Object : Optional_Tree) return Boolean is
      --  Return True if Object denotes the same object whenever it is
      --  evaluated, and is not in the frame of another subprogram.  The
      --  lambda expression evaluates it, and can live as long as the object.
         T : Trees.Tree'Class renames Tree_Ptr_Of (Object).all;
         Sym : constant Sym_Ptr :=
           (if T in Identifier.Tree | Selection.Tree | Qualified_Name.Tree
            then Name_Symbol (Object, From) else null);
      begin
         if Sym /= null then
            At_Library_Level := Frame_Of (Sym.Enclosing_Region) = null;
            return Sym.Kind in Object_Sym_Kind | Param_Sym_Kind
              and then
                (Designated_Type (Symbol_Type (Sym)) = null
                 or else
                   (Not_Null (Sym.Definition)
                    and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
                    and then Obj_Decl.Tree
                      (Tree_Ptr_Of (Sym.Definition).all).Is_Const))
              and then
                (Frame_Of (Sym.Enclosing_Region) = null
                 or else Frame_Of (Sym.Enclosing_Region) = Frame_Of (From));
         elsif T in Selection.Tree then
            declare
               Prefix : Optional_Tree renames Selection.Tree (T).Prefix;
               Its_Type : constant Sym_Ptr := Subtype_Of (Prefix, From);
            begin
               return Its_Type /= null
                 and then Designated_Type (Its_Type) = null
                 and then Is_Fixed (Prefix);
            end;
         elsif T in Invocation.Tree
           and then Not_Null (Invocation.Tree (T).Prefix)
         then
            declare
               Prefix : Optional_Tree renames Invocation.Tree (T).Prefix;
               Its_Type : constant Sym_Ptr := Subtype_Of (Prefix, From);
            begin
               --  An indexed component with literals
               return Its_Type /= null and then Is_Array (Its_Type)
                 and then Is_Fixed (Prefix)
                 and then
                   (for all I in 1 .. Lists.Length (Invocation.Tree
                      (T).Operands) =>
                        Tree_Ptr_Of (Lists.Nth_Element
                          (Invocation.Tree (T).Operands, I)).all in
                            Identifier.Tree
                        and then Strings.To_String (Identifier.Tree
                          (Tree_Ptr_Of (Lists.Nth_Element
                             (Invocation.Tree (T).Operands, I)).all).Str) (1)
                               in '0' .. '9' | '#');
            end;
         else
            return False;
         end if;
      end Is_Fixed;

      Call_Of_It : constant Optional_Tree :=
        (if Tree_Ptr_Of (Name).all in Selection.Tree
         then Concurrent_Call
           (Unresolved_Copy (Name), Lists.Empty_List, From, Pos)
         else Null_Optional_Tree);
      Op, Entry_Op : Sym_Ptr;
      Inputs, Args : Lists.List;
   begin
      if Is_Null (Call_Of_It) then
         return Null_Optional_Tree;
      end if;
      Op := Name_Symbol
        (Invocation.Tree (Tree_Ptr_Of (Call_Of_It).all).Prefix, From);
      if Op = null or else Is_Null (Op.Definition)
        or else Tree_Ptr_Of (Op.Definition).all not in Operation.Tree
      then
         return Null_Optional_Tree;
      end if;
      Entry_Op := Lookup_In_Region
        (Op.Enclosing_Region, Strings.String_Lookup
           (Strings.To_String (Op.Str) & "@Select"));
      if Entry_Op /= null then
         Sem_Error (Name, "An entry does not have the attribute Access");
         return Null_Optional_Tree;
      elsif not Is_Fixed (Selection.Tree (Tree_Ptr_Of (Name).all).Prefix)
      then
         Sem_Error
           (Name, "'Access of a protected subprogram is not supported yet, "
            & "unless the prefix is a protected object declared at library "
            & "level or in the same subprogram, or a component of one");
         return Null_Optional_Tree;
      end if;
      Add_Parameters (Op, 2, Inputs, Args, Pos);
      return Result : constant Optional_Tree := Forwarder
        (Concurrent_Call (Unresolved_Copy (Name), Args, From, Pos), Inputs)
      do
         Operation.Tree (Tree_Ptr_Of (Result).all).Is_Protected_Access := True;
         Operation.Tree (Tree_Ptr_Of (Result).all).Is_Independent :=
           At_Library_Level;
      end return;
   end Protected_Access;

   function Is_Direct_Entry_Call
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
     (Not_Null (Concurrent_Call
        (Unresolved_Copy (Name), Lists.Empty_List, From,
         Find_Source_Pos (Name))));

   function Tag_Attribute
     (Tagged_Type : Sym_Ptr; Object : Optional_Tree; From : Region_Ptr;
      Pos : Position) return Optional_Tree
   is
      function Core (Name : String) return Optional_Tree is
        (Qualified_Name.Make
           (Prefix => Qualified_Name.Make
              (Prefix => Id ("A2X", Pos), Id => Id ("Core", Pos)),
            Id => Id (Name, Pos)));
      Instance : constant Optional_Tree := Invocation.Make
        (Kind => Invocation.Module_Instantiation,
         Prefix => Core ("Type_Tags"),
         Operands => Lists.Make ((1 => Reference_To (Tagged_Type, From, Pos))),
         Source_Pos => Pos);
   begin
      return Call
        (Qualified_Name.Make
           (Prefix => Core ("Tags"), Id => Id ("To_Tag", Pos)),
         Lists.Make
           ((1 => Call
              (Qualified_Name.Make
                 (Prefix => Instance,
                  Id => Id ((if Is_Null (Object) then "Index_Of_Type"
                             else "Index_Of_Object"), Pos)),
               (if Is_Null (Object) then Lists.Empty_List
                else Lists.Make ((1 => Object))), Pos))), Pos);
   end Tag_Attribute;

   function Is_Composite_Object (Name : Optional_Tree; From : Region_Ptr)
     return Boolean is
      Sym : constant Sym_Ptr := Extended_Type (Name, From);
   begin
      return Sym /= null
        and then (Is_Array (Sym) or else Is_Record (Sym)
                  or else Is_Tagged (Sym))
        and then not Is_Function_Call (Name, From);
   end Is_Composite_Object;

   function Address_Value_Call
     (Op : String; Name : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
   --  Return a call of a function of A2X.Core.Address_Values for the object
     (Call
        (Qualified_Name.Make
           (Prefix => Invocation.Make
              (Kind => Invocation.Module_Instantiation,
               Prefix => Qualified_Name.Make
                 (Prefix => Qualified_Name.Make
                    (Prefix => Id ("A2X", Pos), Id => Id ("Core", Pos)),
                  Id => Id ("Address_Values", Pos)),
               Operands => Lists.Make
                 ((1 => Reference_To
                          (Extended_Type (Name, From), From, Pos))),
               Source_Pos => Pos),
            Id => Id (Op, Pos)),
         Lists.Make ((1 => Name)), Pos));

   function Address_Value
     (Name : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
   --  Return an integer expression for the address of Name
   begin
      if Is_Composite_Object (Name, From) then
         return Address_Value_Call
           ("""constant_address_of""", Name, From, Pos);
      elsif Extended_Type (Name, From) /= null
        and then Is_Variable (Name, From)
      then
         return Address_Value_Call ("""address_of""", Name, From, Pos);
      end if;
      --  A scalar constant or a subprogram has no address in the
      --  interpreter, so make up a different one for each entity
      declare
         Entity : constant Sym_Ptr := Name_Symbol (Name, From);
         Number : constant String := Sym_Index'Image
           (if Entity = null then 1 else Entity.Index);
      begin
         return Id (Number (2 .. Number'Last) & "000", Pos);
      end;
   end Address_Value;

   function Same_Storage
     (Left, Right : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree
   is
      Are_Composite : constant Boolean :=
        Is_Composite_Object (Left, From)
          and then Is_Composite_Object (Right, From);

      function Storage (Name : Optional_Tree) return Optional_Tree is
        (if Are_Composite
         then Address_Value_Call ("""storage_of""", Name, From, Pos)
         else Address_Value (Name, From, Pos));
   begin
      return Call
        (Qualified_Name.Make
           (Prefix => Qualified_Name.Make
              (Prefix => Qualified_Name.Make
                 (Prefix => Id ("A2X", Pos), Id => Id ("Core", Pos)),
               Id => Id ("Procedural_Loops", Pos)),
            Id => Id ("Is_Equal", Pos)),
         Lists.Make ((Storage (Left), Storage (Right))), Pos);
   end Same_Storage;

   function Address_Attribute
     (Name : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree
   is
      Value : constant Optional_Tree := Address_Value (Name, From, Pos);
      System_Sym : constant Sym_Ptr :=
        Lookup_In_Region (Library_Region, Strings.String_Lookup ("System"));
   begin
      return Result : constant Optional_Tree := Invocation.Make
        (Kind => Invocation.Class_Aggregate,
         Prefix => Qualified_Name.Make
           (Prefix =>
              (if System_Sym = null then Id ("System", Pos)
               else Reference_To (System_Sym, From, Pos)),
               --  There might not be a with clause for System
            Id => Id ("Address", Pos)),
         Operands => Lists.Make
           ((1 => Reference.Make
               (Key => Id ("Value", Pos), Referent => Value))),
         Source_Pos => Pos)
      do
         Tree_Ptr_Of (Result).Sees_Full_View := True;
      end return;
   end Address_Attribute;

   function Is_Real (Sym : Sym_Ptr) return Boolean is
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Next.Enclosing_Region.Associated_Symbol /= null
           and then
             (Sym_Name (Next.Enclosing_Region.Associated_Symbol) in
                "Floats" | "Fixeds"
              or else
                (Sym_Name (Next) = "Duration"
                 and then Sym_Name
                   (Next.Enclosing_Region.Associated_Symbol) = "Standard"))
         then
            return True;
         end if;
         if Not_Null (Next.Definition)
           and then Tree_Ptr_Of (Next.Definition).all in Type_Decl.Tree
         then
            --  It might be defined directly as Floats (Digits).Float
            declare
               Def : constant Optional_Tree := Type_Decl.Tree
                 (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
            begin
               if Not_Null (Def)
                 and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
                 and then Tree_Ptr_Of (Qualified_Name.Tree
                   (Tree_Ptr_Of (Def).all).Prefix).all in Invocation.Tree
                 and then Subtree_Image (Qualified_Name.Tree
                   (Tree_Ptr_Of (Def).all).Id) in "Float" | "Fixed"
               then
                  return True;
               end if;
            end;
         end if;
         Next := Parent (Next);
      end loop;
      return False;
   end Is_Real;

   function Has_Only_Defaults
     (Name : Optional_Tree; From : Region_Ptr) return Boolean
   is
      Sym : Sym_Ptr := Name_Symbol (Name, From);
      Found : Boolean := False;
   begin
      while Sym /= null loop
         if Sym.Kind /= Operation_Sym_Kind or else Is_Null (Sym.Definition)
           or else Tree_Ptr_Of (Sym.Definition).all not in Operation.Tree
         then
            return False;
         end if;
         declare
            Op : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Sym.Definition).all);
         begin
            if Lists.Is_Empty (Op.Operation_Outputs)
              or else Lists.Is_Empty (Op.Operation_Inputs)
            then
               return False;
               --  Leave a function without parameters to the usual code
            end if;
            Found := Found or else
              (for all I in 1 .. Lists.Length (Op.Operation_Inputs) =>
                 Tree_Ptr_Of (Lists.Nth_Element
                   (Op.Operation_Inputs, I)).all in Param_Decl.Tree
                 and then Not_Null (Param_Decl.Tree
                   (Tree_Ptr_Of (Lists.Nth_Element
                     (Op.Operation_Inputs, I)).all).Param_Default));
         end;
         Sym := Next_Homonym_In_Region (Sym);
      end loop;
      return Found;
   end Has_Only_Defaults;

   function Is_Parameterless_Function (Sym : Sym_Ptr) return Boolean is
      Next : Sym_Ptr := Sym;
   begin
      while Next /= null loop
         if Next.Kind /= Operation_Sym_Kind or else Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Operation.Tree
           or else Lists.Is_Empty (Operation.Tree
             (Tree_Ptr_Of (Next.Definition).all).Operation_Outputs)
           or else not Lists.Is_Empty (Operation.Tree
             (Tree_Ptr_Of (Next.Definition).all).Operation_Inputs)
         then
            return False;
         end if;
         Next := Next_Homonym_In_Region (Next);
      end loop;
      return Sym /= null;
   end Is_Parameterless_Function;

   function Until_Call
     (Date : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree
   is
      function Until_Time (Sym : Sym_Ptr) return Sym_Ptr;

      function Type_Of (OT : Optional_Tree) return Sym_Ptr is
      --  Return the type of OT, which can use operators
         Result : Sym_Ptr := Extended_Type (OT, From);
      begin
         if Result = null and then Not_Null (OT)
           and then Tree_Ptr_Of (OT).all in Binary.Tree
         then
            Result := Type_Of
              (Binary.Tree (Tree_Ptr_Of (OT).all).Left_Operand);
            if Result = null or else Until_Time (Result) = null then
               Result := Type_Of
                 (Binary.Tree (Tree_Ptr_Of (OT).all).Right_Operand);
            end if;
         end if;
         return Result;
      end Type_Of;

      function Until_Time (Sym : Sym_Ptr) return Sym_Ptr is
         Next : Sym_Ptr := Sym;
         Result : Sym_Ptr;
      begin
         for I in 1 .. Max_Chain loop
            exit when Next = null or else Next.Enclosing_Region = null;
            Result := Lookup_In_Region
              (Next.Enclosing_Region, Strings.String_Lookup ("Until_Time"));
            exit when Result /= null;
            Next := Record_Parent (Next);
         end loop;
         return Result;
      end Until_Time;

      Func : constant Sym_Ptr := Until_Time (Type_Of (Date));
   begin
      return
        (if Func = null then Null_Optional_Tree
         else Call
           (Reference_To (Func, From, Pos), Lists.Make ((1 => Date)), Pos));
   end Until_Call;

   function Task_Identity
     (Name : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree
   is
      Sym, Ignore : Sym_Ptr;
      Object : Optional_Tree := Name;
      Number : Optional_Tree;
   begin
      Sym := Extended_Type (Name, From);
      if Sym /= null and then Designated_Type (Sym) /= null then
         Sym := Designated_Type (Sym);
         Object := Call
           (Id ("""deref""", Pos), Lists.Make ((1 => Object)), Pos);
      end if;
      if Sym = null
        or else Concurrent_Entity (Sym, "New", Ignore) = null
      then
         Number := Task_Number_Call (Name, From);
         if Is_Null (Number) then
            return Null_Optional_Tree;
         end if;
      else
         Number := Selection.Make
           (Prefix => Object, Selector => Id ("Id@", Pos));
      end if;
      return Result : constant Optional_Tree := Invocation.Make
        (Kind => Invocation.General_Invocation,
         Prefix => Selection.Make
           (Prefix => Selection.Make
              (Prefix => Id ("Ada", Pos),
               Selector => Id ("Task_Identification", Pos)),
            Selector => Id ("Task_Id", Pos)),
         Operands => Lists.Make ((1 => Number)),
         Source_Pos => Pos)
      do
         Tree_Ptr_Of (Result).Sees_Full_View := True;
      end return;
   end Task_Identity;

   function Position_Of (Str, Pattern : String) return Natural is
     (Ada.Strings.Fixed.Index (Str, Pattern));

   function Is_Concurrent_Body (T : Operation.Tree) return Boolean is
      Name : constant String :=
        (if Is_Null (T.Name)
           or else Tree_Ptr_Of (T.Name).all not in Identifier.Tree
         then "" else Strings.To_String
           (Identifier.Tree (Tree_Ptr_Of (T.Name).all).Str));
   begin
      return Not_Null (T.Statements)
        and then (Position_Of (Name, "@Body") > 0
                  or else Position_Of (Name, "@Barrier@") > 0);
   end Is_Concurrent_Body;

   procedure Expand_Concurrent_Body
     (T : in out Operation.Tree; From : Region_Ptr)
   is
      package Name_Sets is new Ada.Containers.Indefinite_Ordered_Sets
        (String);
      Name : constant String := Strings.To_String
        (Identifier.Tree (Tree_Ptr_Of (T.Name).all).Str);
      Pos : constant Position := Find_Source_Pos (T.Name);
      Unit : constant String :=
        Name (Name'First ..
          Integer'Max (Position_Of (Name, "@Body"),
                       Position_Of (Name, "@Barrier@")) - 1);
      Used, Params : Name_Sets.Set;
      Decls : Lists.List;
      Unit_Sym : constant Sym_Ptr :=
        Type_Symbol (Id (Unit & "@Self", Pos), From);
      Unit_Type : Sym_Ptr;

      function Lower (Str : String) return String
        renames Ada.Characters.Handling.To_Lower;

      procedure Note_Name (Str : String) is
      begin
         Used.Include (Str);
         --  The lexer uses the same spelling for all occurrences of a name
      end Note_Name;

      function Return_Statement (Value : Optional_Tree) return Optional_Tree
        is
        (Control_Stmt.Make
           (Kind => Control_Stmt.Return_Stmt,
            Applies_To => Control_Stmt.Operation_Body,
            Id => Null_Optional_Tree,
            Values => Value,
            Source_Pos => Pos));

      procedure Add_Renaming (New_Name : String; Value : Optional_Tree) is
      begin
         Lists.Append (Decls, Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Ptr_Of (Id (New_Name, Pos)).all),
            Is_Var => False,
            Is_Const => False,
            Is_Ref => True,
            Is_Optional => False,
            Obj_Type => Null_Optional_Tree,
            Obj_Value => Value));
      end Add_Renaming;

      procedure Add_Wrapper (Op : Sym_Ptr; Op_Name : String) is
      --  Declare a subprogram that calls the operation Op for the current
      --  instance
         Def : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Op.Definition).all);
         Inputs, Actuals : Lists.List;
         Is_Function : constant Boolean :=
           not Lists.Is_Empty (Def.Operation_Outputs);
         Statement : Optional_Tree;
         Outputs : Lists.List;
      begin
         if Is_Function then
            Lists.Append (Outputs, Instances.Deep_Copy
              (Lists.Nth_Element (Def.Operation_Outputs, 1)));
         end if;
         Lists.Append (Actuals, Id ("Self@", Pos));
         for I in 2 .. Lists.Length (Def.Operation_Inputs) loop
            declare
               Param : constant Optional_Tree := Instances.Deep_Copy
                 (Lists.Nth_Element (Def.Operation_Inputs, I));
            begin
               Lists.Append (Inputs, Param);
               Lists.Append (Actuals, Unresolved_Copy
                 (Param_Decl.Tree (Tree_Ptr_Of (Param).all).Name));
            end;
         end loop;
         Statement := Call (Id (Sym_Name (Op), Pos), Actuals, Pos);
         if Is_Function then
            Statement := Return_Statement (Statement);
         end if;
         Lists.Append (Decls, Operation.Make
           (Name => Id (Op_Name, Pos),
            Operation_Kind => Def.Operation_Kind,
            Operation_Inputs => Inputs,
            Operation_Outputs => Outputs,
            Preconditions => Null_Optional_Tree,
            Postconditions => Null_Optional_Tree,
            Is_Def => True,
            Statements => Statement));
      end Add_Wrapper;

      Self : constant Optional_Tree := Id ("Self@", Pos);

      procedure Add_Components is
      --  Declare renamings for the components that are used.  The symbols of
      --  the components might not exist yet, so look at the declaration.
         Def : Optional_Tree := Unit_Type.Definition;
      begin
         if Is_Null (Def) or else Tree_Ptr_Of (Def).all not in Type_Decl.Tree
         then
            return;
         end if;
         Def := Type_Decl.Tree (Tree_Ptr_Of (Def).all).Type_Definition;
         if Not_Null (Def) and then Tree_Ptr_Of (Def).all in Invocation.Tree
         then
            Def := Invocation.Tree (Tree_Ptr_Of (Def).all).Prefix;
         end if;
         if Is_Null (Def) or else Tree_Ptr_Of (Def).all not in Module.Tree
         then
            return;
         end if;
         declare
            Exports : Lists.List renames
              Module.Tree (Tree_Ptr_Of (Def).all).Module_Exports;
         begin
            for I in 1 .. Lists.Length (Exports) loop
               if Tree_Ptr_Of (Lists.Nth_Element (Exports, I)).all in
                 Obj_Decl.Tree
               then
                  declare
                     Comp : constant String := Strings.To_String
                       (Obj_Decl.Tree (Tree_Ptr_Of
                         (Lists.Nth_Element (Exports, I)).all).Name.Str);
                  begin
                     if Used.Contains (Comp)
                       and then not Params.Contains (Lower (Comp))
                       and then Position_Of (Comp, "@") = 0
                     then
                        Add_Renaming
                          (Comp,
                           Selection.Make
                             (Prefix => Copy_Tree (Self),
                              Selector => Id (Comp, Pos)));
                     end if;
                  end;
               end if;
            end loop;
         end;
      end Add_Components;

      Seen : Name_Sets.Set;
      --  The profiles for which there is a wrapper.  The declaration and the
      --  body of a subprogram can both have a symbol.

      function Profile (Op : Sym_Ptr) return String is
         Def : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Op.Definition).all);
         Result : Ada.Strings.Unbounded.Unbounded_String :=
           Ada.Strings.Unbounded.To_Unbounded_String (Sym_Name (Op));
      begin
         for I in 2 .. Lists.Length (Def.Operation_Inputs) loop
            Ada.Strings.Unbounded.Append
              (Result, ";" & Lower (Subtree_Image (Param_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element
                   (Def.Operation_Inputs, I)).all).Param_Type)));
         end loop;
         return Ada.Strings.Unbounded.To_String (Result);
      end Profile;
   begin
      if Unit_Sym = null then
         return;
      end if;
      Unit_Type := Declared_Type (Unit_Sym);
      Instances.Note_Names (T.Statements, Note_Name'Unrestricted_Access);
      for I in 1 .. Lists.Length (T.Operation_Inputs) loop
         Params.Include (Lower (Strings.To_String (Identifier.Tree
           (Tree_Ptr_Of (Param_Decl.Tree (Tree_Ptr_Of
             (Lists.Nth_Element (T.Operation_Inputs, I)).all).Name).all)
                .Str)));
      end loop;

      if Used.Contains (Unit)
        and then Sym_Name (Unit_Type) = Unit
        and then not Params.Contains (Lower (Unit))
      then
         Add_Renaming (Unit, Self);
      end if;

      Add_Components;

      for Op_Name of Used loop
         if not Params.Contains (Lower (Op_Name)) then
            declare
               Op : Sym_Ptr := Lookup_In_Region_Chain
                 (From, Strings.String_Lookup (Unit & "@Body@" & Lower (Op_Name)));
            begin
               --  Do not take the index of an entry for that of a subprogram
               if Lookup_In_Region_Chain
                 (From, Strings.String_Lookup (Unit & "@Barrier@" & Lower (Op_Name)))
                 = null
               then
                  while Op /= null loop
                     if Op.Kind = Operation_Sym_Kind
                       and then Not_Null (Op.Definition)
                       and then Tree_Ptr_Of (Op.Definition).all in
                         Operation.Tree
                       and then not Seen.Contains (Profile (Op))
                     then
                        Seen.Include (Profile (Op));
                        Add_Wrapper (Op, Op_Name);
                     end if;
                     Op := Next_Homonym_In_Region (Op);
                  end loop;
               end if;
            end;
         end if;
      end loop;

      if Lists.Is_Empty (Decls) then
         return;
      end if;
      if T.Is_Expression_Function then
         T.Is_Expression_Function := False;
         T.Statements := Return_Statement (T.Statements);
      end if;
      T.Statements := Binary.Make
        (Operator => Binary.Then_Stmt_Op,
         Left_Operand => Instances.Sequence (Decls),
         Right_Operand => Block_Stmt.Make
           (Source_Pos => Pos,
            Block_Body => T.Statements,
            Check_Label => True),
         Source_Pos => Pos);
   end Expand_Concurrent_Body;

   procedure Add_Predicate_Filter
     (T : in out For_Loop_Construct.Tree; From : Region_Ptr);

   function Num_Progenitors (Sym : Sym_Ptr) return Natural is
      Mod_Tree : constant Optional_Tree := Module_Of (Sym);
   begin
      return
        (if Is_Null (Mod_Tree) then 0
         else Lists.Length (Module.Tree
           (Tree_Ptr_Of (Mod_Tree).all).Implements_Interfaces));
   end Num_Progenitors;

   function Progenitor (Sym : Sym_Ptr; N : Positive) return Sym_Ptr is
      Item : constant Optional_Tree := Lists.Nth_Element
        (Module.Tree (Tree_Ptr_Of (Module_Of (Sym)).all)
           .Implements_Interfaces, N);
   begin
      return Declared_Type (Type_Symbol
        ((if Tree_Ptr_Of (Item).all in Param_Decl.Tree
          then Param_Type (Item) else Item), Sym.Enclosing_Region));
   end Progenitor;

   procedure Get_Iterator_Type
     (Sym : Sym_Ptr; Its_Type, Has_Element, Cursor : out Sym_Ptr) is

      procedure Search (From : Sym_Ptr; Depth : Natural);
      --  Look at the type From and its ancestors.  Of several iterator types
      --  take the one with the most operations.

      function Rank (T : Sym_Ptr) return Natural is
        (if T = null then 0
         elsif Sym_Name (T) = "Forward_Iterator" then 1
         elsif Sym_Name (T) = "Reversible_Iterator" then 2
         elsif Sym_Name (T) = "Parallel_Iterator" then 3
         elsif Sym_Name (T) = "Parallel_Reversible_Iterator" then 4
         else 0);

      procedure Search (From : Sym_Ptr; Depth : Natural) is
         Next : Sym_Ptr := From;
         Next_Has_Element, Next_Cursor : Sym_Ptr;
      begin
         for I in 1 .. Max_Chain loop
            Next := Declared_Type (Next);
            exit when Next = null or else Next.Enclosing_Region = null;
            Next_Has_Element := Lookup_In_Region
              (Next.Enclosing_Region, Strings.String_Lookup ("Has_Element"));
            Next_Cursor := Lookup_In_Region
              (Next.Enclosing_Region, Strings.String_Lookup ("Cursor"));
            if Next_Has_Element /= null and then Next_Cursor /= null
              and then Rank (Next) > 0
            then
               if Rank (Next) > Rank (Its_Type) then
                  Its_Type := Next;
                  Has_Element := Next_Has_Element;
                  Cursor := Next_Cursor;
               end if;
               return;
            end if;
            if Depth < Max_Chain then
               for N in 1 .. Num_Progenitors (Next) loop
                  Search (Progenitor (Next, N), Depth + 1);
               end loop;
            end if;
            Next := Record_Parent (Next);
         end loop;
      end Search;
   begin
      Its_Type := null;
      Has_Element := null;
      Cursor := null;
      Search (Sym, 0);
   end Get_Iterator_Type;

   function Is_Integer_Literal (OT : Optional_Tree) return Boolean;

   Chunk_Name : constant String := "K@Chunk";
   --  The parameter of a loop over chunks

   function Chunk_Support (Name : String; Args : Lists.List; Pos : Position)
     return Optional_Tree is
     (Call
        (Qualified_Name.Make
           (Prefix => Qualified_Name.Make
              (Prefix => Qualified_Name.Make
                 (Prefix => Id ("A2X", Pos), Id => Id ("Core", Pos)),
               Id => Id ("Parallel_Loops", Pos)),
            Id => Id (Name, Pos)),
         Args, Pos));

   function Standard_Integer (Pos : Position) return Optional_Tree is
     (Selection.Make
        (Prefix => Id ("Standard", Pos), Selector => Id ("Integer", Pos)));

   function Max_Chunks (Count : Optional_Tree) return Optional_Tree is
      Pos : constant Position := Find_Source_Pos (Count);
   begin
      return Chunk_Support
        ("Max_Chunks",
         Lists.Make ((1 => Call
           (Property.Make
              (Operand => Standard_Integer (Pos),
               Property_Id => Id ("@Val", Pos), Source_Pos => Pos),
            Lists.Make ((1 => Count)), Pos))), Pos);
   end Max_Chunks;

   function Bound_Type (Value : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Return the type of a bound of a range, if it can be told without
   --  overload resolution.  This includes X'First and X'First (N).
      Args : Lists.List;
      Attribute : Optional_Tree := Value;
      Prefix_Type : Sym_Ptr;
      Dimension : Positive := 1;
   begin
      if Is_Null (Value) then
         return null;
      elsif Is_Integer_Literal (Value) then
         return Type_Symbol (Standard_Integer (Find_Source_Pos (Value)), From);
      elsif Tree_Ptr_Of (Value).all in Unary.Tree then
         return Bound_Type
           (Unary.Tree (Tree_Ptr_Of (Value).all).Operand, From);
      elsif Tree_Ptr_Of (Value).all in Invocation.Tree
        and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix)
      then
         Attribute := Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix;
         Args := Invocation.Tree (Tree_Ptr_Of (Value).all).Operands;
      end if;
      if Tree_Ptr_Of (Attribute).all in Property.Tree
        and then Subtree_Image
          (Property.Tree (Tree_Ptr_Of (Attribute).all).Property_Id) in
            "@First" | "@Last" | "@Range"
      then
         if Lists.Length (Args) = 1
           and then Is_Integer_Literal (Lists.Nth_Element (Args, 1))
         then
            Dimension := Positive'Value
              (Subtree_Image (Lists.Nth_Element (Args, 1)));
         end if;
         Attribute := Property.Tree (Tree_Ptr_Of (Attribute).all).Operand;
         Prefix_Type := Type_Symbol (Attribute, From);
         if Prefix_Type = null then
            Prefix_Type := Extended_Type (Attribute, From);
         end if;
         if Prefix_Type = null or else not Is_Array (Prefix_Type) then
            return Prefix_Type;
         end if;
         return Find
           ((if Dimension = 1 then Prefix_Type
             else Row_Type (Prefix_Type, Dimension)), "Index_1");
      elsif Tree_Ptr_Of (Value).all in Binary.Tree then
         Prefix_Type := Bound_Type
           (Binary.Tree (Tree_Ptr_Of (Value).all).Left_Operand, From);
         return
           (if Prefix_Type /= null
              and then not Is_Integer_Literal
                (Binary.Tree (Tree_Ptr_Of (Value).all).Left_Operand)
            then Prefix_Type
            else Bound_Type
              (Binary.Tree (Tree_Ptr_Of (Value).all).Right_Operand, From));
      end if;
      return Extended_Type (Value, From);
   end Bound_Type;

   procedure Get_Discrete_Range
     (Iter : Iterator.Tree; From : Region_Ptr;
      Its_Type : out Sym_Ptr; Low, High : out Optional_Tree) is
   --  Return the bounds of the range that Iter goes through, and its type or
   --  subtype.  Its_Type is null if it is not known at this point.
      Value : constant Optional_Tree := Iter.Obj_Value;
      Pos : constant Position := Find_Source_Pos (Iter.Name);

      procedure Get_Array_Bounds
        (Object : Property.Tree; Args : Lists.List) is
      --  Object is X'Range, with the dimension in Args

         function Array_Bound (Name : String) return Optional_Tree is
            Result : constant Optional_Tree := Property.Make
              (Operand => Unresolved_Copy (Object.Operand),
               Property_Id => Id (Name, Pos), Source_Pos => Pos);
         begin
            return
              (if Lists.Is_Empty (Args) then Result
               else Call
                 (Result, Lists.Make
                    ((1 => Unresolved_Copy (Lists.Nth_Element (Args, 1)))),
                  Pos));
         end Array_Bound;
      begin
         if Subtree_Image (Object.Property_Id) = "@Range" then
            Low := Array_Bound ("@First");
            High := Array_Bound ("@Last");
         end if;
      end Get_Array_Bounds;
   begin
      Low := Null_Optional_Tree;
      High := Null_Optional_Tree;
      Its_Type := (if Is_Null (Iter.Obj_Type) then null
                   else Type_Symbol (Iter.Obj_Type, From));
      if Is_Interval (Value) then
         Low := Binary.Tree (Tree_Ptr_Of (Value).all).Left_Operand;
         High := Binary.Tree (Tree_Ptr_Of (Value).all).Right_Operand;
      elsif Not_Null (Value)
        and then Tree_Ptr_Of (Value).all in Property.Tree
      then
         Get_Array_Bounds
           (Property.Tree (Tree_Ptr_Of (Value).all), Lists.Empty_List);
      elsif Not_Null (Value)
        and then Tree_Ptr_Of (Value).all in Invocation.Tree
        and then Not_Null
          (Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix)
        and then Tree_Ptr_Of
          (Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix).all in
            Property.Tree
      then
         Get_Array_Bounds
           (Property.Tree (Tree_Ptr_Of (Invocation.Tree
              (Tree_Ptr_Of (Value).all).Prefix).all),
            Invocation.Tree (Tree_Ptr_Of (Value).all).Operands);
      else
         if Its_Type = null and then Not_Null (Value) then
            Its_Type := Type_Symbol (Value, From);
         end if;
         if Its_Type /= null then
            Low := Bound_Or_Base (Its_Type, "First", From, Pos);
            High := Bound_Or_Base (Its_Type, "Last", From, Pos);
         end if;
         return;
      end if;
      if Its_Type = null and then Not_Null (Low) then
         Its_Type := Bound_Type (Low, From);
         if Its_Type = null or else Is_Integer_Literal (Low) then
            --  The other one can tell more than a literal
            declare
               High_Type : constant Sym_Ptr := Bound_Type (High, From);
            begin
               if High_Type /= null then
                  Its_Type := High_Type;
               end if;
            end;
         end if;
      end if;
   end Get_Discrete_Range;

   ------------- Trees for loops over chunks -------------

   function Number (N : Natural; Pos : Position) return Optional_Tree is
     (Id (N'Image (2 .. N'Image'Last), Pos));

   function Sum (Left, Right : Optional_Tree) return Optional_Tree is
     (Binary.Make
        (Binary.Plus_Op, Left, Right, Source_Pos => Find_Source_Pos (Left)));

   function Difference (Left, Right : Optional_Tree) return Optional_Tree is
     (Binary.Make
        (Binary.Minus_Op, Left, Right, Source_Pos => Find_Source_Pos (Left)));

   function Attribute_Of
     (Sym : Sym_Ptr; Name : String; Value : Optional_Tree; From : Region_Ptr)
      return Optional_Tree is
   --  Return Sym'Name (Value)
     (Call
        (Property.Make
           (Operand => Reference_To (Sym, From, Find_Source_Pos (Value)),
            Property_Id => Id (Name, Find_Source_Pos (Value)),
            Source_Pos => Find_Source_Pos (Value)),
         Lists.Make ((1 => Value)), Find_Source_Pos (Value)));

   function Base_Of (Sym : Sym_Ptr) return Sym_Ptr is
     (if Base_Subtype (Sym) /= null then Base_Subtype (Sym)
      else Declared_Type (Sym));

   function Range_Length
     (Base : Sym_Ptr; First, Last : Optional_Tree; From : Region_Ptr)
      return Optional_Tree is
     (Sum
        (Difference
           (Attribute_Of (Base, "@Pos", Last, From),
            Attribute_Of (Base, "@Pos", First, From)),
         Number (1, Find_Source_Pos (First))));

   function Constant_Object (Name, Mark, Value : Optional_Tree)
     return Optional_Tree is
     (Obj_Decl.Make
        (Name => Identifier.Tree (Tree_Ptr_Of (Name).all),
         Is_Var => False,
         Is_Const => True,
         Is_Ref => False,
         Is_Optional => False,
         Obj_Type => Mark,
         Obj_Value => Value));

   Default_Max_Chunks : constant := 8;
   --  Used for iterators if there is no chunk specification

   procedure Expand_Chunk_Specification
     (Spec : Optional_Tree; Prefix : String; From : Region_Ptr;
      Pos : Position; Constants, Params : in out Lists.List) is
   --  Append the declaration of the constant Prefix & "Max", the maximum
   --  number of chunks, to Constants.  Append the declaration of the chunk
   --  parameter to Params, if there is one.  It uses Chunk_Name, which begins
   --  with zero.
      C_Type, C_Base : Sym_Ptr;
      C_Low, C_High : Optional_Tree;

      procedure Add_Max (Value : Optional_Tree) is
      begin
         Lists.Append (Constants, Constant_Object
           (Id (Prefix & "Max", Pos), Standard_Integer (Pos), Value));
      end Add_Max;
   begin
      if Is_Null (Spec) then
         Add_Max (Number (Default_Max_Chunks, Pos));
      elsif Tree_Ptr_Of (Spec).all in Iterator.Tree then
         Get_Discrete_Range
           (Iterator.Tree (Tree_Ptr_Of (Spec).all), From, C_Type, C_Low,
            C_High);
         if C_Type = null or else Is_Real (C_Type) then
            Legality_Error ("The range of the chunk parameter is not discrete",
                            Src_Pos => Pos);
            C_Type := Type_Symbol (Standard_Integer (Pos), From);
            C_Low := Number (1, Pos);
            C_High := Number (1, Pos);
         end if;
         C_Base := Base_Of (C_Type);
         Lists.Append (Constants, Constant_Object
           (Id (Prefix & "Chunk", Pos), Reference_To (C_Base, From, Pos),
            C_Low));
         Add_Max
           (Max_Chunks
              (Range_Length (C_Base, Id (Prefix & "Chunk", Pos), C_High,
                             From)));
         Lists.Append (Params, Constant_Object
           (Iterator.Tree (Tree_Ptr_Of (Spec).all).Name,
            Reference_To (C_Type, From, Pos),
            Attribute_Of
              (C_Base, "@Val",
               Sum
                 (Attribute_Of
                    (C_Base, "@Pos", Id (Prefix & "Chunk", Pos), From),
                  Id (Chunk_Name, Pos)), From)));
      else
         Add_Max (Max_Chunks (Spec));
      end if;
   end Expand_Chunk_Specification;

   function With_Declarations
     (Decls : Lists.List; Statement : Optional_Tree; Pos : Position)
      return Optional_Tree is
     (Block_Stmt.Make
        (Source_Pos => Pos,
         Block_Body =>
           (if Lists.Is_Empty (Decls) then Statement
            else Binary.Make
              (Operator => Binary.Then_Stmt_Op,
               Left_Operand => Instances.Sequence (Decls),
               Right_Operand => Statement,
               Source_Pos => Pos)),
         Check_Label => False));

   function Chunk_Iterator (Num : Optional_Tree; Pos : Position)
     return Optional_Tree is
   --  Return an iterator for the chunks 0 .. Num - 1
     (Iterator.Make
        (Kind => Iterator.Set_Iterator,
         Name => Id (Chunk_Name, Pos),
         Is_Ref => False,
         Obj_Type => Standard_Integer (Pos),
         Obj_Value => Interval
           (Number (0, Pos), Difference (Num, Number (1, Pos)), Pos)));

   function Chunk_Prefix (Pos : Position) return String is
     (Strings.To_String (Symbols.Generate_Unique_Label (Pos, "@Chunks_"))
      & "_");

   procedure Expand_Chunks
     (T : in out For_Loop_Construct.Tree; From : Region_Ptr) is
   --  Expand a parallel loop over a discrete range with a chunk
   --  specification.
   --
   --     parallel (C in R) for I in D when F loop S; end loop;
   --
   --  becomes
   --
   --     First@ : constant T := D'First;
   --     Length@ : constant Integer := D'Length;
   --     Max@ : constant Integer := Max_Chunks (R'Length);
   --     Num@ : constant Integer := Num_Chunks (Max@, Length@);
   --     parallel for K@ in 0 .. Num@ - 1 loop
   --        C : constant R := R'Val (R'Pos (R'First) + K@);
   --        for I in T'Val (T'Pos (First@) + Start (K@, Num@, Length@)) ..
   --          T'Val (T'Pos (First@) + Start (K@ + 1, Num@, Length@) - 1)
   --          when F loop S; end loop;
   --     end loop;
   --
   --  If the type of the range is not known, then there is one chunk.
      Pos : constant Position := Find_Source_Pos (T.Chunk_Spec);
      Iter_Tree : constant Optional_Tree := Lists.Nth_Element (T.Iterators, 1);
      Iter : Iterator.Tree renames
        Iterator.Tree (Tree_Ptr_Of (Iter_Tree).all);
      Prefix : constant String := Chunk_Prefix (Pos);
      Its_Type, Base : Sym_Ptr;
      Low, High : Optional_Tree;
      Inner : Optional_Tree;
      Params : Lists.List;

      function Hidden_Name (Name : String) return Optional_Tree is
        (Id (Prefix & Name, Pos));

      procedure Add_Integer (Name : String; Value : Optional_Tree) is
      begin
         Lists.Append (T.Prologue, Constant_Object
           (Hidden_Name (Name), Standard_Integer (Pos), Value));
      end Add_Integer;

      function Start_Of (Chunk : Optional_Tree) return Optional_Tree is
        (Sum
           (Attribute_Of (Base, "@Pos", Hidden_Name ("First"), From),
            Chunk_Support
              ("Start",
               Lists.Make
                 ((Chunk, Hidden_Name ("Num"), Hidden_Name ("Length"))),
               Pos)));
   begin
      Expand_Chunk_Specification
        (T.Chunk_Spec, Prefix, From, Pos, T.Prologue, Params);
      T.Chunk_Spec := Null_Optional_Tree;

      Get_Discrete_Range (Iter, From, Its_Type, Low, High);
      if Its_Type /= null and then Not_Null (Low) then
         Base := Base_Of (Its_Type);
         Lists.Append (T.Prologue, Constant_Object
           (Hidden_Name ("First"), Reference_To (Base, From, Pos), Low));
         Add_Integer
           ("Length", Range_Length (Base, Hidden_Name ("First"), High, From));
         Add_Integer
           ("Num", Chunk_Support
              ("Num_Chunks",
               Lists.Make ((Hidden_Name ("Max"), Hidden_Name ("Length"))),
               Pos));
         if Is_Null (Iter.Obj_Type) then
            Iter.Obj_Type := Reference_To (Its_Type, From, Pos);
         end if;
         Iter.Obj_Value := Interval
           (Attribute_Of
              (Base, "@Val", Start_Of (Id (Chunk_Name, Pos)), From),
            Attribute_Of
              (Base, "@Val",
               Difference
                 (Start_Of (Sum (Id (Chunk_Name, Pos), Number (1, Pos))),
                  Number (1, Pos)), From), Pos);
      else
         Add_Integer ("Num", Number (1, Pos));
      end if;

      Iterator.Add_Direction (Iter_Tree, For_Loop_Construct.Forward_Str);
      Inner := For_Loop_Construct.Make
        (Source_Pos => Find_Source_Pos (Iter.Name),
         Kind => T.Kind,
         Iterators => T.Iterators,
         Filter => Lists.Empty_List,
         Loop_Body => T.Loop_Body,
         Direction => Strings.Null_U_String,
         Check_Label => False);
      For_Loop_Construct.Tree (Tree_Ptr_Of (Inner).all).Filter := T.Filter;
      T.Filter := Null_Optional_Tree;
      T.Loop_Body := With_Declarations (Params, Inner, Pos);
      T.Iterators := Lists.Make
        ((1 => Chunk_Iterator (Hidden_Name ("Num"), Pos)));
   end Expand_Chunks;

   function Chunk_Parameters (T : For_Loop_Construct.Tree) return Lists.List is
      Result : Lists.List;
      Statements : Optional_Tree;
   begin
      if Lists.Length (T.Iterators) = 1
        and then Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, 1)).all in
          Iterator.Tree
        and then Subtree_Image (Iterator.Tree (Tree_Ptr_Of
          (Lists.Nth_Element (T.Iterators, 1)).all).Name) = Chunk_Name
      then
         Statements := Block_Stmt.Tree (Tree_Ptr_Of (T.Loop_Body).all)
           .Block_Body;
         if Tree_Ptr_Of (Statements).all in Binary.Tree then
            Lists.Append
              (Result,
               Binary.Tree (Tree_Ptr_Of (Statements).all).Left_Operand);
            Statements :=
              Binary.Tree (Tree_Ptr_Of (Statements).all).Right_Operand;
         end if;
         if Tree_Ptr_Of (Statements).all in For_Loop_Construct.Tree then
            Lists.Append (Result, Lists.Nth_Element (For_Loop_Construct.Tree
              (Tree_Ptr_Of (Statements).all).Iterators, 1));
         end if;
      end if;
      return Result;
   end Chunk_Parameters;

   function Is_Temporary (Name : Optional_Tree; From : Region_Ptr)
     return Boolean;
   --  Return True if Name denotes the result of a function call or an
   --  aggregate, or a part of one, so that it does not outlive the
   --  statement or loop scheme that it is in

   function Is_Temporary (Name : Optional_Tree; From : Region_Ptr)
     return Boolean is

      function Is_Reference (Sym : Sym_Ptr) return Boolean is
      --  Return True if a value of type Sym refers to some other object
        (Designated_Type (Sym) /= null
         or else Aspect_Name (Sym, "Implicit_Dereference") /= "");

      function Call_Result return Sym_Ptr is
      --  Return the type of the result, where Name is a function call
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
         Prefix : constant Optional_Tree :=
           (if T in Invocation.Tree then Invocation.Tree (T).Prefix else Name);
         Num_Args : constant Natural :=
           (if T in Invocation.Tree
            then Lists.Length (Invocation.Tree (T).Operands) else 0);
         Sym : constant Sym_Ptr := Name_Symbol (Prefix, From);
      begin
         if Sym /= null and then Sym.Kind = Operation_Sym_Kind then
            return Result_Type (For_Call (Sym, Num_Args));
         end if;
         declare
            Sel : Selection.Tree renames
              Selection.Tree (Tree_Ptr_Of (Prefix).all);
         begin
            return Result_Type (For_Call
              (Operation_Of
                 (Extended_Type (Sel.Prefix, From),
                  Strings.To_String
                    (Identifier.Tree (Tree_Ptr_Of (Sel.Selector).all).Str)),
               Num_Args + 1));
         end;
      end Call_Result;

      Result, Sym : Sym_Ptr;
   begin
      if Is_Null (Name) then
         return False;
      elsif Is_Function_Call (Name, From) then
         Result := Call_Result;
         return Result /= null and then not Is_Reference (Result);
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      begin
         if T in Selection.Tree then
            Result := Extended_Type (Name, From);
            return Is_Temporary (Selection.Tree (T).Prefix, From)
              and then Result /= null and then not Is_Reference (Result);
         elsif T not in Invocation.Tree then
            return False;
         end if;
         declare
            Inv : Invocation.Tree renames Invocation.Tree (T);
            Operand : constant Optional_Tree :=
              (if Lists.Length (Inv.Operands) = 1
               then Lists.Nth_Element (Inv.Operands, 1)
               else Null_Optional_Tree);
         begin
            if Inv.Kind = Invocation.Container_Aggregate then
               return True;
            elsif Inv.Kind = Invocation.Class_Aggregate then
               --  A qualified expression with a name is a view of the object
               return Is_Null (Operand)
                 or else Tree_Ptr_Of (Operand).all not in
                   Identifier.Tree | Selection.Tree | Invocation.Tree
                 or else Is_Temporary (Operand, From);
            elsif Is_Null (Inv.Prefix) then
               return False;
            end if;
            Sym := Name_Symbol (Inv.Prefix, From);
            if Sym /= null and then Sym.Kind = Type_Sym_Kind then
               --  A type conversion
               return Is_Temporary (Operand, From);
            end if;
            Result := Extended_Type (Name, From);
            return Is_Temporary (Inv.Prefix, From)
              and then Result /= null and then not Is_Reference (Result);
         end;
      end;
   end Is_Temporary;

   procedure Check_Iterated_Container
     (Iterate : Optional_Tree; From : Region_Ptr) is
   --  Iterate is the iterator name of a loop "for C in Iterate".  If it is a
   --  call of an iterator function of Ada.Containers for a temporary, then
   --  produce a warning, since the container is finalized when the iterator
   --  has been created, while tampering with it is prohibited.
   --  RM 7.6.1 (17.2/1), A.18.2 (91/5, 230.2/5)
      T : Trees.Tree'Class renames Tree_Ptr_Of (Iterate).all;
      Name : constant Optional_Tree :=
        (if T in Invocation.Tree then Invocation.Tree (T).Prefix else Iterate);
      Num_Args : constant Natural :=
        (if T in Invocation.Tree
         then Lists.Length (Invocation.Tree (T).Operands) else 0);
      Op : Sym_Ptr;
      Container : Optional_Tree;
   begin
      if not Is_Function_Call (Iterate, From) then
         return;
      end if;
      Op := Name_Symbol (Name, From);
      if Op /= null and then Op.Kind = Operation_Sym_Kind then
         if Num_Args = 0 then
            return;
         end if;
         Container := Lists.Nth_Element (Invocation.Tree (T).Operands, 1);
         if Tree_Ptr_Of (Container).all in Reference.Tree then
            Container := Reference.Tree (Tree_Ptr_Of (Container).all).Referent;
         end if;
      else
         Container := Selection.Tree (Tree_Ptr_Of (Name).all).Prefix;
         Op := Operation_Of
           (Extended_Type (Container, From),
            Strings.To_String (Identifier.Tree (Tree_Ptr_Of (Selection.Tree
              (Tree_Ptr_Of (Name).all).Selector).all).Str));
      end if;
      if Op /= null and then Not_Null (Op.Definition)
        and then Ada.Strings.Fixed.Index
          (Strings.To_String (Strings.To_U_String
             (Find_Source_Pos (Op.Definition).File)),
           "/ada_rts/ada-containers-") > 0
        and then Aspect_Name
          (Extended_Type (Container, From), "Default_Iterator") /= ""
        --  Otherwise it is the cursor for Iterate_Subtree
        and then Is_Temporary (Container, From)
      then
         Sem_Warning
           ("The container is finalized before the loop starts, so "
            & "Program_Error is raised; use ""for ... of"", or declare a "
            & "renaming of the container before the loop",
            Src_Pos => Find_Source_Pos (Iterate));
      end if;
   end Check_Iterated_Container;

   procedure Expand_One_Loop
     (T : in out For_Loop_Construct.Tree; From : Region_Ptr);

   function Needs_Loop (T : For_Loop_Construct.Tree; From : Region_Ptr)
     return Boolean is
   --  Return True if the engine cannot evaluate the quantified expression T by
   --  itself, because it iterates over a container, an iterator, an array with
   --  several dimensions, or the result of a function call
      Container, Iterate_Type, Has_Element, Cursor : Sym_Ptr;
      use type Iterator.Iterator_Kind_Enum;
   begin
      if Lists.Length (T.Iterators) /= 1
        or else Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, 1)).all not in
          Iterator.Tree
      then
         return False;
      end if;
      declare
         Iter : Iterator.Tree renames Iterator.Tree
           (Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, 1)).all);
      begin
         if Is_Null (Iter.Obj_Value)
           or else Subtree_Image (Iter.Name) (1) = '@'
         then
            --  A check of type invariants goes over an array row by row; see
            --  Invariant_Test
            return False;
         elsif Iter.Kind = Iterator.Each_Value then
            Container := Extended_Type (Iter.Obj_Value, From);
            return Container /= null
              and then
                (if Is_Array (Container)
                 then Find (Container, "Row") /= null
                   or else Is_Function_Call (Iter.Obj_Value, From)
                 else Aspect_Name (Container, "Default_Iterator") /= "");
         elsif Not_Null (Iter.Obj_Type) or else Is_Interval (Iter.Obj_Value)
           or else Type_Symbol (Iter.Obj_Value, From) /= null
         then
            return False;
         end if;
         Container := Extended_Type (Iter.Obj_Value, From);
         if Container = null or else Is_Array (Container) then
            return False;
         end if;
         Get_Iterator_Type (Container, Iterate_Type, Has_Element, Cursor);
         return Iterate_Type /= null;
      end;
   end Needs_Loop;

   procedure Expand_Quantified
     (T : in out For_Loop_Construct.Tree; From : Region_Ptr) is
   --  Turn the quantified expression "(for all E of V when F => P)" into
   --
   --     (declare
   --         Q@1 : Boolean := True;
   --         for E of V when F loop
   --            if P then null; else Q@1 := False; exit; end if;
   --         end loop;
   --      begin Q@1)
   --
   --  and "for some" into the same with "False" and "not P".
      Pos : constant Position := For_Loop_Construct.Find_Source_Pos (T);
      Is_All : constant Boolean := For_Loop_Construct."="
        (T.Kind, For_Loop_Construct.Univ_Quantified_Expr);

      function Result_Name return Optional_Tree is
        (Id (Quantified_Result, Pos));

      function Value (Is_True : Boolean) return Optional_Tree is
        (Id ((if Is_True then "#True" else "#False"), Pos));

      function Control (Kind : Control_Stmt.Control_Stmt_Enum;
        Applies_To : Control_Stmt.Exitable_Construct_Enum)
          return Optional_Tree is
        (Control_Stmt.Make
           (Kind => Kind,
            Applies_To => Applies_To,
            Id => Null_Optional_Tree,
            Values => Null_Optional_Tree,
            Source_Pos => Pos));

      Go_On : constant Optional_Tree :=
        Control (Control_Stmt.Null_Stmt, Control_Stmt.Operation_Body);
      Stop : constant Optional_Tree := Instances.Sequence (Lists.Make
        ((Assign_Stmt.Make
            (Assign_Operator => Assign_Stmt.Assign_Op,
             LHS => Result_Name,
             RHS => Value (not Is_All)),
          Control (Control_Stmt.Exit_Stmt, Control_Stmt.Loop_Stmt))));
      Element_Loop : constant Optional_Tree := For_Loop_Construct.Make
        (Source_Pos => Pos,
         Kind => For_Loop_Construct.For_Loop_Statement,
         Iterators => T.Iterators,
         Filter => Lists.Empty_List,
         Loop_Body => Conditional.Make
           (Source_Pos => Find_Source_Pos (T.Loop_Body),
            Kind => Conditional.If_Stmt,
            Cond => T.Loop_Body,
            Then_Part => (if Is_All then Go_On else Stop),
            Else_Part => (if Is_All then Stop else Go_On)),
         Direction => T.Direction,
         Check_Label => False);
      Decls : Lists.List;
      Num_Old : Natural := 0;

      procedure Move_Old (OT : in out Optional_Tree);
      --  Declare a name for each X'Old within OT, and use this name instead.
      --  The names are evaluated before the loop, where the value on entry is
      --  available, and nested quantified expressions have none left.  X cannot
      --  depend on the loop, RM 6.1.1 (27/5).

      procedure Move_Old (OT : in out Optional_Tree) is
      begin
         if Is_Null (OT) then
            return;
         elsif Tree_Ptr_Of (OT).all in Property.Tree
           and then Ada.Characters.Handling.To_Lower (Subtree_Image
             (Property.Tree (Tree_Ptr_Of (OT).all).Property_Id)) = "@old"
         then
            Num_Old := Num_Old + 1;
            declare
               Name : constant String := "Old@" & Ada.Strings.Fixed.Trim
                 (Integer'Image (Num_Old), Ada.Strings.Left);
               Old_Type : constant Sym_Ptr := Extended_Type (OT, From);
            begin
               Lists.Append (Decls, Obj_Decl.Make
                 (Name => Identifier.Tree (Tree_Ptr_Of (Id (Name, Pos)).all),
                  Is_Var => False,
                  Is_Const => False,
                  Is_Ref => True,
                  Is_Optional => False,
                  Obj_Type =>
                    (if Old_Type = null then Null_Optional_Tree
                     else Reference_To (Old_Type, From, Pos)),
                  Obj_Value => OT));
               OT := Id (Name, Find_Source_Pos (OT));
            end;
            return;
         end if;
         for I in 1 .. Num_Operands (Tree_Ptr_Of (OT).all) loop
            declare
               Opnd : Optional_Tree := Nth_Operand (Tree_Ptr_Of (OT).all, I);
            begin
               Move_Old (Opnd);
               Set_Nth_Operand (Tree_Ptr_Of (OT).all, I, Opnd);
            end;
         end loop;
         if Tree_Ptr_Of (OT).all in For_Loop_Construct.Tree then
            Move_Old (For_Loop_Construct.Tree (Tree_Ptr_Of (OT).all).Filter);
         end if;
      end Move_Old;
   begin
      Move_Old (T.Filter);
      Move_Old
        (Conditional.Tree (Tree_Ptr_Of (For_Loop_Construct.Tree
           (Tree_Ptr_Of (Element_Loop).all).Loop_Body).all).Cond);
      Move_Old
        (Iterator.Tree (Tree_Ptr_Of
           (Lists.Nth_Element (T.Iterators, 1)).all).Obj_Value);
      For_Loop_Construct.Tree (Tree_Ptr_Of (Element_Loop).all).Filter :=
        T.Filter;
      T.Kind := For_Loop_Construct.Declare_Expr;
      Lists.Append
        (Decls, Obj_Decl.Make
            (Name => Identifier.Tree (Tree_Ptr_Of (Result_Name).all),
             Is_Var => True,
             Is_Const => False,
             Is_Ref => False,
             Is_Optional => False,
             Obj_Type => Selection.Make
               (Prefix => Id ("Standard", Pos),
                Selector => Id ("Boolean", Pos)),
             Obj_Value => Value (Is_All)));
      Lists.Append (Decls, Element_Loop);
      T.Prologue := Decls;
      T.Iterators := Lists.Empty_List;
      T.Filter := Null_Optional_Tree;
      T.Direction := Strings.Null_U_String;
      T.Loop_Body := Result_Name;
   end Expand_Quantified;

   procedure Expand_Loop
     (T : in out For_Loop_Construct.Tree; From : Region_Ptr) is
      use type For_Loop_Construct.For_Loop_Kind_Enum;
   begin
      if T.Kind in For_Loop_Construct.Univ_Quantified_Expr
          | For_Loop_Construct.Existential_Quantified_Expr
        and then Needs_Loop (T, From)
      then
         Expand_Quantified (T, From);
         return;
      end if;
      Expand_One_Loop (T, From);
      if Not_Null (T.Chunk_Spec)
        and then T.Kind = For_Loop_Construct.For_Loop_Statement
      then
         Expand_Chunks (T, From);
      end if;
   end Expand_Loop;

   procedure Expand_One_Loop
     (T : in out For_Loop_Construct.Tree; From : Region_Ptr) is
      use type Iterator.Iterator_Kind_Enum;
      use type For_Loop_Construct.For_Loop_Kind_Enum;

      function Block (Decls : Lists.List; Statements : Optional_Tree;
        Pos : Position) return Optional_Tree is
        (Block_Stmt.Make
           (Source_Pos => Pos,
            Block_Body => Binary.Make
              (Operator => Binary.Then_Stmt_Op,
               Left_Operand => Instances.Sequence (Decls),
               Right_Operand => Statements,
               Source_Pos => Pos),
            Check_Label => False));

      function Declare_Object
        (Name : Optional_Tree; Mark, Value : Optional_Tree;
         Is_Const, Is_Ref : Boolean := False) return Optional_Tree is
        (Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Ptr_Of (Name).all),
            Is_Var => not Is_Const and not Is_Ref,
            Is_Const => Is_Const and not Is_Ref,
            Is_Ref => Is_Ref,
            Is_Optional => False,
            Obj_Type => Mark,
            Obj_Value => Value));
   begin
      Add_Predicate_Filter (T, From);
      if T.Kind /= For_Loop_Construct.For_Loop_Statement
        or else Lists.Length (T.Iterators) /= 1
        or else Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, 1)).all
          not in Iterator.Tree
      then
         return;
      end if;
      declare
         Iter : Iterator.Tree renames Iterator.Tree
           (Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, 1)).all);
         Pos : constant Position := For_Loop_Construct.Find_Source_Pos (T);
         Container_Name : constant String := Strings.To_String
           (Symbols.Generate_Unique_Label (Pos, "@Container_"));
         --  Of a constant that is declared in the region of the loop
         Is_Of : constant Boolean := Iter.Kind = Iterator.Each_Value;
         Is_Reverse : constant Boolean :=
           Strings."=" (Iter.Direction, For_Loop_Construct.Reverse_Str);
         Is_Parallel : Boolean :=
           Strings."=" (T.Direction, For_Loop_Construct.Concurrent_Str);
         Prefix : constant String := Chunk_Prefix (Pos);
         Params : Lists.List;
         Element_Loop : Optional_Tree;
         Container, Iterate_Type, Has_Element, Cursor : Sym_Ptr;
         Container_Type : Sym_Ptr;
         View : Sym_Ptr := null;
         --  Type of the object that replaces the container, if not null
         Iterate, Element, Loop_Param, Update, Object : Optional_Tree;
         Decls : Lists.List;
         Is_Named_Iterator : Boolean := False;
         --  True for "for C in Object"

         function It return Optional_Tree is (Id ("@Iterator", Pos));
         function Cur return Optional_Tree is (Id ("@Cursor", Pos));
         function Of_It (Op : String) return Optional_Tree is
           (Selection.Make (Prefix => It, Selector => Id (Op, Pos)));
         function Chunk_Index return Optional_Tree is
           (Sum (Id (Chunk_Name, Pos), Number (1, Pos)));

         procedure Expand_Slice_Loop is
         --  Expand "for X of A (L .. H) loop S; end loop;" to
         --
         --     Low@ : constant T'Base := L;
         --     High@ : constant T'Base := H;
         --     Length@ : constant Integer := A (Low@ .. High@)'Length;
         --     for K@ in Low@ .. High@ loop
         --        X : T renames A (K@);
         --        S;
         --     end loop;
         --
         --  so that X is a variable if A is one.  The bounds are evaluated
         --  and checked once.
            Slice : Invocation.Tree renames
              Invocation.Tree (Tree_Ptr_Of (Iter.Obj_Value).all);
            Bounds : Binary.Tree renames Binary.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Slice.Operands, 1)).all);
            Base : constant Sym_Ptr := Base_Of (Find (Container, "Index_1"));
            Array_Name : constant Optional_Tree := Slice.Prefix;
            Low : constant Optional_Tree := Bounds.Left_Operand;
            High : constant Optional_Tree := Bounds.Right_Operand;
            New_Iter : Optional_Tree;

            function Hidden (Name : String) return Optional_Tree is
              (Id (Prefix & Name, Pos));
         begin
            Lists.Append (T.Prologue, Constant_Object
              (Hidden ("Low"), Reference_To (Base, From, Pos), Low));
            Lists.Append (T.Prologue, Constant_Object
              (Hidden ("High"), Reference_To (Base, From, Pos), High));
            Lists.Append (T.Prologue, Constant_Object
              (Hidden ("Count"), Standard_Integer (Pos),
               Property.Make
                 (Operand => Invocation.Make
                    (Kind => Slice.Kind,
                     Prefix => Copy_Tree (Array_Name),
                     Operands => Lists.Make
                       ((1 => Interval
                          (Hidden ("Low"), Hidden ("High"), Pos))),
                     Source_Pos => Pos),
                  Property_Id => Id ("@Length", Pos), Source_Pos => Pos)));
            if Not_Null (T.Filter) then
               T.Loop_Body := Conditional.Make
                 (Source_Pos => Find_Source_Pos (T.Filter),
                  Kind => Conditional.If_Stmt,
                  Cond => Nth_Operand (Tree_Ptr_Of (T.Filter).all, 1),
                  Then_Part => T.Loop_Body,
                  Else_Part => Null_Optional_Tree);
               T.Filter := Null_Optional_Tree;
            end if;
            T.Loop_Body := Block
              (Lists.Make ((1 => Declare_Object
                 (Iter.Name, Iter.Obj_Type,
                  Invocation.Make
                    (Kind => Invocation.General_Invocation,
                     Prefix => Array_Name,
                     Operands => Lists.Make ((1 => Id ("K@", Pos))),
                     Source_Pos => Pos),
                  Is_Ref => True))),
               T.Loop_Body, Pos);
            New_Iter := Iterator.Make
              (Kind => Iterator.Set_Iterator,
               Name => Id ("K@", Pos),
               Is_Ref => False,
               Obj_Type => Reference_To (Base, From, Pos),
               Obj_Value => Interval (Hidden ("Low"), Hidden ("High"), Pos));
            if not Is_Parallel then
               Iterator.Add_Direction
                 (New_Iter,
                  (if Is_Reverse then For_Loop_Construct.Reverse_Str
                   else For_Loop_Construct.Forward_Str));
            end if;
            T.Iterators := Lists.Make ((1 => New_Iter));
         end Expand_Slice_Loop;

         procedure Expand_Matrix_Loop is
         --  Expand a loop over the components of an array with several
         --  dimensions.  A single loop is needed for "exit".  The last
         --  index varies fastest, or the first one if the convention of the
         --  type is Fortran, RM 5.5.2 (11/3).
            Is_Fortran : constant Boolean :=
              Aspect_Name (Container, "Convention") /= "";
            Object : Optional_Tree := Iter.Obj_Value;
            Decls, Indexes : Lists.List;
            Num_Dims : Natural := 0;

            function Number (N : Positive) return Optional_Tree is
              (Id (N'Image (2 .. N'Image'Last), Pos));

            function Binary_Op
              (Op : Binary.Binary_Operator_Enum; Left, Right : Optional_Tree)
               return Optional_Tree is
              (Binary.Make (Op, Left, Right, Source_Pos => Pos));

            function Of_Object (Name : String; Dim : Positive)
              return Optional_Tree is
              (Call
                 (Property.Make
                    (Operand => Copy_Tree (Object),
                     Property_Id => Id (Name, Pos), Source_Pos => Pos),
                  Lists.Make ((1 => Number (Dim))), Pos));

            function Length_From (Dim : Positive) return Optional_Tree is
            --  Return the product of the lengths from dimension Dim onward
              (if Dim > Num_Dims then Id ("1", Pos)
               elsif Dim = Num_Dims then Of_Object ("@Length", Dim)
               else Conditional.Make
                 (Source_Pos => Pos,
                  Kind => Conditional.If_Expr,
                  Cond => Binary_Op
                    (Binary.Equal_Op, Of_Object ("@Length", Dim),
                     Id ("0", Pos)),
                  Then_Part => Id ("0", Pos),
                  Else_Part => Binary_Op
                    (Binary.Times_Op, Of_Object ("@Length", Dim),
                     Length_From (Dim + 1))));
            --  An array without rows does not know their length

            function Length_Before (Dim : Positive) return Optional_Tree is
            --  Return the product of the lengths of the dimensions before Dim,
            --  for use in the body of the loop
              (if Dim = 1 then Id ("1", Pos)
               elsif Dim = 2 then Of_Object ("@Length", 1)
               else Binary_Op
                 (Binary.Times_Op, Length_Before (Dim - 1),
                  Of_Object ("@Length", Dim - 1)));

            function Of_Index (Name : String; Dim : Positive;
              Value : Optional_Tree) return Optional_Tree is
              (Call
                 (Property.Make
                    (Operand => Reference_To
                       (Find
                          ((if Dim = 1 then Container
                            else Row_Type (Container, Dim)), "Index_1"),
                        From, Pos),
                     Property_Id => Id (Name, Pos), Source_Pos => Pos),
                  Lists.Make ((1 => Value)), Pos));

            New_Iter : Optional_Tree;
         begin
            if Is_Function_Call (Iter.Obj_Value, From)
              or else Is_Slice (Iter.Obj_Value)
            then
               Object := Id (Container_Name, Pos);
               Lists.Append
                 (Decls, Declare_Object
                    (Object, Null_Optional_Tree, Iter.Obj_Value,
                     Is_Const => True));
            end if;
            for Dim in 1 .. Max_Chain loop
               exit when Dim > 1 and then Row_Type (Container, Dim) =
                 Row_Type (Container, Dim - 1);
               Num_Dims := Dim;
            end loop;
            for Dim in 1 .. Num_Dims loop
               Lists.Append
                 (Indexes, Of_Index
                    ("@Val", Dim, Binary_Op
                       (Binary.Plus_Op,
                        Of_Index ("@Pos", Dim, Of_Object ("@First", Dim)),
                        Binary_Op
                          (Binary.Mod_Op,
                           Binary_Op
                             (Binary.Divide_Op, Id ("K@", Pos),
                              (if Is_Fortran then Length_Before (Dim)
                               else Length_From (Dim + 1))),
                           Of_Object ("@Length", Dim)))));
            end loop;
            if Not_Null (T.Filter) then
               T.Loop_Body := Conditional.Make
                 (Source_Pos => Find_Source_Pos (T.Filter),
                  Kind => Conditional.If_Stmt,
                  Cond => Nth_Operand (Tree_Ptr_Of (T.Filter).all, 1),
                  Then_Part => T.Loop_Body,
                  Else_Part => Null_Optional_Tree);
               T.Filter := Null_Optional_Tree;
            end if;
            T.Loop_Body := Block
              (Lists.Make ((1 => Declare_Object
                 (Iter.Name, Iter.Obj_Type,
                  Invocation.Make
                    (Kind => Invocation.General_Invocation,
                     Prefix => Copy_Tree (Object),
                     Operands => Indexes,
                     Source_Pos => Pos),
                  Is_Ref => True))),
               T.Loop_Body, Pos);
            New_Iter := Iterator.Make
              (Kind => Iterator.Set_Iterator,
               Name => Id ("K@", Pos),
               Is_Ref => False,
               Obj_Type => Selection.Make
                 (Prefix => Id ("Standard", Pos),
                  Selector => Id ("Integer", Pos)),
               Obj_Value => Interval
                 (Id ("0", Pos),
                  Binary_Op
                    (Binary.Minus_Op, Length_From (1), Id ("1", Pos)), Pos));
            if Strings."/=" (T.Direction, For_Loop_Construct.Concurrent_Str)
            then
               Iterator.Add_Direction
                 (New_Iter,
                  (if Is_Reverse then For_Loop_Construct.Reverse_Str
                   else For_Loop_Construct.Forward_Str));
            end if;
            T.Iterators := Lists.Make ((1 => New_Iter));
            if not Lists.Is_Empty (Decls) then
               T.Prologue := Decls;
            end if;
         end Expand_Matrix_Loop;
      begin
         if Is_Null (Iter.Obj_Value)
           or else (not Is_Of
             and then (Not_Null (Iter.Obj_Type)
               or else Is_Interval (Iter.Obj_Value)
               or else Type_Symbol (Iter.Obj_Value, From) /= null))
         then
            return;
         end if;
         if Is_Of then
            Slice_Views.Find_Range (Iter.Obj_Value, From);
            Slice_Views.Expand_Name (Iter.Obj_Value, From);
         end if;
         Container := Extended_Type (Iter.Obj_Value, From);
         if Is_Of and then Container /= null and then Is_Array (Container)
           and then Is_Slice (Iter.Obj_Value)
           and then Find (Container, "Index_1") /= null
           and then not Is_Function_Call
             (Invocation.Tree (Tree_Ptr_Of (Iter.Obj_Value).all).Prefix, From)
         then
            Expand_Slice_Loop;
            return;
         elsif Is_Of and then Container /= null and then Is_Array (Container)
           and then
             (Find (Container, "Row") /= null or else Not_Null (T.Chunk_Spec))
         then
            Expand_Matrix_Loop;
            return;
         elsif Container = null then
            return;
         elsif Is_Array (Container) then
            if Is_Of and then Is_Function_Call (Iter.Obj_Value, From) then
               --  Call the function just once
               T.Prologue := Lists.Make ((1 => Declare_Object
                 (Id (Container_Name, Pos), Null_Optional_Tree, Iter.Obj_Value,
                  Is_Const => True)));
               Iter.Obj_Value := Id (Container_Name, Pos);
            end if;
            return;
         end if;

         if Is_Of then
            if Aspect_Name (Container, "Default_Iterator") = "" then
               return;
            end if;
            View := Iterator_Views.View_For (Iter.Obj_Value, From);
            if View /= null then
               Container := View;
            end if;
            Iterate_Type := Result_Type (For_Call
              (Operation_Of
                 (Container, Aspect_Name (Container, "Default_Iterator")),
               Num_Args => 1));
            if Is_Function_Call (Iter.Obj_Value, From)
              or else
                (Tree_Ptr_Of (Iter.Obj_Value).all in Invocation.Tree
                 and then Invocation.Tree
                   (Tree_Ptr_Of (Iter.Obj_Value).all).Kind in
                     Invocation.Class_Aggregate
                       | Invocation.Container_Aggregate)
            then
               --  Call the function, or evaluate the qualified expression,
               --  only once
               Object := Id (Container_Name, Pos);
               Lists.Append
                 (Decls, Declare_Object
                    (Object, Reference_To
                       ((if View = null then Container
                         else Extended_Type (Iter.Obj_Value, From)),
                        From, Pos),
                     Iter.Obj_Value, Is_Const => True));
            else
               Object := Iter.Obj_Value;
            end if;
            if View /= null then
               --  @View : View (Container'Unchecked_Access);
               --  The container can also be a constant.
               Object := Call
                 (Id ("""access_to""", Pos),
                  Lists.Make ((1 => Copy_Tree (Object))), Pos);
               Tree_Ptr_Of (Object).Sees_Full_View := True;
               Object := Property.Make
                 (Operand => Invocation.Make
                    (Kind => Invocation.General_Invocation,
                     Prefix => Reference_To (View, From, Pos),
                     Operands => Lists.Make ((1 => Object)),
                     Source_Pos => Pos),
                  Property_Id => Id ("@Default", Pos), Source_Pos => Pos);
               Lists.Append
                 (Decls, Declare_Object
                    (Id ("@View", Pos), Reference_To (View, From, Pos),
                     Object));
               Object := Id ("@View", Pos);
            end if;
            Iterate := Selection.Make
              (Prefix => Copy_Tree (Object),
               Selector => Id
                 (Aspect_Name (Container, "Default_Iterator"), Pos));
         else
            Iterate_Type := Container;
            Iterate := Iter.Obj_Value;
            Is_Named_Iterator :=
              Tree_Ptr_Of (Iterate).all in
                Identifier.Tree | Selection.Tree | Invocation.Tree
              and then not Is_Function_Call (Iterate, From);
         end if;

         Container_Type := Iterate_Type;
         Get_Iterator_Type
           (Container_Type, Iterate_Type, Has_Element, Cursor);
         if Iterate_Type = null then
            return;
         end if;
         if not Is_Of then
            Check_Iterated_Container (Iterate, From);
         end if;
         if Is_Parallel
           and then Sym_Name (Iterate_Type) not in
             "Parallel_Iterator" | "Parallel_Reversible_Iterator"
         then
            Legality_Error
              ((if Is_Of
                then "The default iterator of " & Sym_Name (Container)
                else "This")
               & " is not a parallel iterator, so the loop cannot be "
               & "parallel", Src_Pos => Find_Source_Pos (Iter.Name));
            Is_Parallel := False;
         end if;

         if Is_Of then
            Element := Indexed_Container
              (Copy_Tree (Iter.Obj_Value), Lists.Make ((1 => Cur)), From,
               Want_Variable => True, Pos => Pos,
               Object => Copy_Tree (Object), View => View);
            if Is_Null (Element) then
               return;
            end if;
            Loop_Param := Declare_Object
              (Iter.Name,
               (if Not_Null (Iter.Obj_Type) then Iter.Obj_Type
                else Reference_To
                  (Inherited (Container, "Iterator_Element"), From, Pos)),
               Element,
               Is_Const => True,
               Is_Ref => Tree_Ptr_Of (Element).all in Invocation.Tree
                 and then Tree_Ptr_Of (Invocation.Tree
                   (Tree_Ptr_Of (Element).all).Prefix).all in Identifier.Tree);
            --  Otherwise it is not a dereference
         else
            Loop_Param := Declare_Object
              (Iter.Name, Reference_To (Cursor, From, Pos), Cur,
               Is_Const => True);
         end if;
         Update := Assign_Stmt.Make
           (Assign_Operator => Assign_Stmt.Assign_Op,
            LHS => Cur,
            RHS => Call
              (Of_It (if Is_Reverse then "Previous" else "Next"),
               (if Is_Parallel then Lists.Make ((Cur, Chunk_Index))
                else Lists.Make ((1 => Cur))), Pos));
         if Is_Named_Iterator then
            --  The loop uses the object itself, RM 5.5.2 (10/3).  A copy would
            --  be finalized once more.
            Lists.Append
              (Decls, Declare_Object
                 (It, Null_Optional_Tree, Iterate, Is_Ref => True));
         else
            Lists.Append
              (Decls, Declare_Object
                 (It, Qualifier.Qualify
                    ((Qualifier.Is_Polymorphic => True, others => False),
                     Reference_To (Iterate_Type, From, Pos)), Iterate,
                  Is_Const => not Is_Parallel));
            --  It lives as long as the objects that are passed for explicitly
            --  aliased parameters of Iterate, like the renaming of a value
            Obj_Decl.Tree
              (Tree_Ptr_Of (Lists.Nth_Element
                 (Decls, Lists.Length (Decls))).all).Is_Renamed_Value := True;
         end if;
         if Not_Null (T.Filter) then
            --  The loop parameter is declared in the loop body
            T.Loop_Body := Conditional.Make
              (Source_Pos => Find_Source_Pos (T.Filter),
               Kind => Conditional.If_Stmt,
               Cond => Nth_Operand (Tree_Ptr_Of (T.Filter).all, 1),
               Then_Part => T.Loop_Body,
               Else_Part => Null_Optional_Tree);
            T.Filter := Null_Optional_Tree;
         end if;
         Element_Loop := Block
           (Lists.Make ((1 => Declare_Object
              (Cur, Reference_To (Cursor, From, Pos),
               (if Is_Parallel
                then Call
                  (Of_It ("First"), Lists.Make ((1 => Chunk_Index)), Pos)
                else Of_It (if Is_Reverse then "Last" else "First"))))),
            While_Stmt.Make
              (Source_Pos => Pos,
               While_Cond => Call
                 (Reference_To (Has_Element, From, Pos),
                  Lists.Make ((1 => Cur)), Pos),
               Loop_Body => Instances.Sequence (Lists.Make
                 ((Block (Lists.Make ((1 => Loop_Param)), T.Loop_Body, Pos),
                   Update))),
               End_With_Values => Null_Optional_Tree,
               Check_Label => False,
               Label => Null_Optional_Tree),
            Pos);
         if Is_Parallel then
            --  RM 5.5.2 (10.1/6 .. 10.4/5)
            Expand_Chunk_Specification
              (T.Chunk_Spec, Prefix, From,
               (if Is_Null (T.Chunk_Spec) then Pos
                else Find_Source_Pos (T.Chunk_Spec)), Decls, Params);
            Element_Loop := For_Loop_Construct.Make
              (Source_Pos => Pos,
               Kind => T.Kind,
               Iterators => Lists.Make
                 ((1 => Chunk_Iterator (Id (Prefix & "Num", Pos), Pos))),
               Filter => Lists.Empty_List,
               Loop_Body => With_Declarations (Params, Element_Loop, Pos),
               Direction => For_Loop_Construct.Concurrent_Str,
               Check_Label => False);
            Element_Loop := Instances.Sequence
              (Lists.Make
                 ((Call
                     (Of_It ("Split_Into_Chunks"),
                      Lists.Make ((1 => Id (Prefix & "Max", Pos))), Pos),
                   Constant_Object
                     (Id (Prefix & "Num", Pos), Standard_Integer (Pos),
                      Of_It ("Chunk_Count")),
                   Element_Loop)));
            T.Direction := Strings.Null_U_String;
         end if;
         T.Chunk_Spec := Null_Optional_Tree;
         T.Loop_Body := With_Declarations (Decls, Element_Loop, Pos);
         T.Iterators := Lists.Make ((1 => Iterator.Make
           (Kind => Iterator.Set_Iterator,
            Name => Id ("@Once", Pos),
            Is_Ref => False,
            Obj_Type => Selection.Make
              (Prefix => Id ("Standard", Pos), Selector => Id ("Integer", Pos)),
            Obj_Value => Interval (Id ("1", Pos), Id ("1", Pos), Pos))));
      end;
   end Expand_One_Loop;

   function Has_Numeric_Range (Sym : Sym_Ptr) return Boolean is
   --  Return True if Sym comes from a declaration like "type T is range L ..
   --  H".  Its bounds are parameters of a module rather than constants.
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null
           or else Is_Base_Subtype (Next);
         if Sym_Name (Next) = "Short_Integer"
           and then Next.Enclosing_Region.Associated_Symbol /= null
           and then Sym_Name (Next.Enclosing_Region.Associated_Symbol) =
             "Standard"
         then
            return True;
         end if;
         exit when not Is_Strict_Ada_Region (Next.Enclosing_Region)
           or else Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Type_Decl.Tree;
         declare
            Def : constant Optional_Tree := Type_Decl.Tree
              (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
         begin
            if Not_Null (Def)
              and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
              and then Tree_Ptr_Of
                (Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Prefix).all in
                  Invocation.Tree
              and then Tree_Ptr_Of
                (Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Id).all in
                  Identifier.Tree
            then
               return Strings.To_String
                 (Identifier.Tree
                    (Tree_Ptr_Of (Qualified_Name.Tree
                       (Tree_Ptr_Of (Def).all).Id).all).Str) in
                         "Integer"
                 and then Lists.Length
                   (Invocation.Tree
                      (Tree_Ptr_Of (Qualified_Name.Tree
                         (Tree_Ptr_Of (Def).all).Prefix).all).Operands) > 0;
            end if;
         end;
         Next := Parent (Next);
      end loop;
      return False;
   end Has_Numeric_Range;

   procedure Get_Bounds
     (Sym : Sym_Ptr; From : Region_Ptr; Pos : Position;
      Low, High : out Optional_Tree) is
   --  Return the bounds of the scalar subtype Sym, as values of its type.
   --  Both are null trees if it has no constraint.
      function Convert (Attribute : String) return Optional_Tree is
         Result : constant Optional_Tree :=
           Bound (Sym, Attribute, 0, From, Pos);
      begin
         if Is_Null (Result) then
            return Bound_Or_Base (Sym, Attribute, From, Pos);
         else
            return Result;
         end if;
      end Convert;
   begin
      if Not_Null (Bound (Sym, "First", 0, From, Pos))
        or else Not_Null (Bound (Sym, "Last", 0, From, Pos))
        or else Has_Numeric_Range (Sym)
      then
         Low := Convert ("First");
         High := Convert ("Last");
      else
         Low := Null_Optional_Tree;
         High := Null_Optional_Tree;
      end if;
   end Get_Bounds;

   function Have_Same_Bounds
     (Left, Right : Sym_Ptr; From : Region_Ptr) return Boolean is
      Pos : constant Position := PSC.Source_Positions.Null_Source_Position;
      Low, High, Other_Low, Other_High : Optional_Tree;
   begin
      Get_Bounds (Left, From, Pos, Low, High);
      Get_Bounds (Right, From, Pos, Other_Low, Other_High);
      return Is_Null (Low) = Is_Null (Other_Low)
        and then
          (Is_Null (Low)
           or else
             (Subtree_Image (Low) = Subtree_Image (Other_Low)
              and then Subtree_Image (High) = Subtree_Image (Other_High)));
   end Have_Same_Bounds;

   function Validity
     (Name : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
      Sym : constant Sym_Ptr := Subtype_Of (Name, From);
      Is_Set : constant Optional_Tree := Unary.Make
        (Operator => Unary.Not_Null_Op, Operand => Copy_Tree (Name));
   begin
      return
        (if Sym = null then Is_Set
         else Binary.Make
           (Binary.And_Then_Op, Is_Set,
            (if Lists.Is_Empty (Literals_Of (Sym)) or else Has_Predicate (Sym)
               or else Not_Null (Bound (Sym, "First", 0, From, Pos))
             then Membership
               (Copy_Tree (Name), Reference_To (Sym, From, Pos), From, Pos)
             else Membership
               (Copy_Tree (Name),
                Interval
                  (Static_Literal (0, Sym, From, Pos),
                   Static_Literal
                     (Static_Integer (Lists.Length (Literals_Of (Sym)) - 1),
                      Sym, From, Pos), Pos), From, Pos)),
            Source_Pos => Pos));
   end Validity;

   function Is_Last_Check (OT : Optional_Tree) return Boolean is
   --  Return True for a call that was made by Checked_Last
     (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Invocation.Tree
      and then Lists.Length
        (Invocation.Tree (Tree_Ptr_Of (OT).all).Operands) = 4
      and then Not_Null (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix)
      and then Ada.Strings.Fixed.Index
        (Subtree_Image (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix),
         "check_last") > 0);

   procedure Evaluate_Range_Once (Const : Sym_Ptr) is
      Marker : constant String := "@First";
      Name : constant String := Sym_Name (Const);
      From : constant Region_Ptr := Const.Enclosing_Region;
      I : constant Natural := Ada.Strings.Fixed.Index
        (Name, Marker, Going => Ada.Strings.Backward);

      function Sibling (Which : String) return Sym_Ptr is
        (Lookup_In_Region
           (From, Strings.String_Lookup
              (Name (Name'First .. I - 1) & "@" & Which
               & Name (I + Marker'Length .. Name'Last))));

      High, Last : Sym_Ptr;
   begin
      if I = 0 then
         return;
      end if;
      High := Sibling ("High");
      Last := Sibling ("Last");
      if High = null or else Last = null
        or else Tree_Ptr_Of (High.Definition).all not in Obj_Decl.Tree
        or else Tree_Ptr_Of (Last.Definition).all not in Obj_Decl.Tree
        or else Tree_Ptr_Of (Const.Definition).all not in Obj_Decl.Tree
      then
         return;
      end if;
      declare
         Low : Optional_Tree renames Obj_Decl.Tree
           (Tree_Ptr_Of (Const.Definition).all).Obj_Value;
         Upper : Optional_Tree renames Obj_Decl.Tree
           (Tree_Ptr_Of (Last.Definition).all).Obj_Value;
         Obj : constant Optional_Tree := Object_Of_Range (Low, Upper, From);
         Pos : Position;
      begin
         if Is_Null (Obj) then
            return;
         end if;
         Pos := Find_Source_Pos (Obj);
         Low := Rename_In_Declare
           ("@Prefix", Obj, Bound_Of_Object (Low, Pos), Pos,
            Statement => Assign_Stmt.Make
              (Assign_Operator => Assign_Stmt.Assign_Op,
               LHS => Identifier.Make (High.Str, Pos),
               RHS => Bound_Of_Object (Upper, Pos)));
         Upper := Identifier.Make (High.Str, Pos);
      end;
   end Evaluate_Range_Once;

   function Checked_Last
     (Value : Optional_Tree; Const, Sym : Sym_Ptr) return Optional_Tree is
      Marker : constant String := "@Last";
      Name : constant String := Sym_Name (Const);
      From : constant Region_Ptr := Const.Enclosing_Region;
      Pos : Position;
      I : Natural;
      First_Sym : Sym_Ptr;
      Low, High : Optional_Tree;
   begin
      I := Ada.Strings.Fixed.Index
        (Name, Marker, Going => Ada.Strings.Backward);
      if I = 0 or else Is_Null (Value) or else Sym = null
        or else Is_Last_Check (Value) or else Is_Array (Sym)
        or else Find (Sym, "Last") = Const
      then
         return Value;
      end if;
      if Lookup_In_Region_Chain
        (From, Strings.String_Lookup
           (Name (Name'First .. I - 1) & "@Of_Base")) /= null
      then
         --  A subtype of T'Base
         return Value;
      end if;
      First_Sym := Lookup_In_Region_Chain
        (From, Strings.String_Lookup
           (Name (Name'First .. I - 1) & "@First"
            & Name (I + Marker'Length .. Name'Last)));
      if First_Sym = null or else Is_Null (First_Sym.Definition)
        or else First_Sym.Enclosing_Region /= From
        or else Tree_Ptr_Of (First_Sym.Definition).all not in Obj_Decl.Tree
        or else
          (Always_In_Range (Value, Sym)
           and then Always_In_Range
             (Obj_Decl.Tree
                (Tree_Ptr_Of (First_Sym.Definition).all).Obj_Value, Sym))
      then
         return Value;
      end if;
      Pos := Find_Source_Pos (Value);
      Get_Bounds (Sym, From, Pos, Low, High);
      if Is_Null (Low) or else Is_Null (High) then
         return Value;
      end if;
      return Call
        (Member (Sym, """check_last""", From, Pos),
         Lists.Make
           ((Value, Identifier.Make (First_Sym.Str, Pos), Low, High)), Pos);
   end Checked_Last;

   procedure Get_Static_Value
     (OT : Optional_Tree; Value : out Long_Long_Integer; Known : out Boolean;
      In_Bound : Boolean := False)
   is
   --  Set Known if OT is an integer literal, perhaps with a minus sign,
   --  or Integer'First or Integer'Last.  When In_Bound is True, OT is the
   --  value of a hidden constant, and might be converted to a type.
   begin
      Value := 0;
      Known := False;
      if Is_Null (OT) then
         return;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Identifier.Tree then
            declare
               Str : constant String :=
                 Strings.To_String (Identifier.Tree (T).Str);
            begin
               if Str'Length in 1 .. 18
                 and then Str (Str'First) in '0' .. '9'
                 and then (for all C of Str => C in '0' .. '9' | '_')
               then
                  Value := Long_Long_Integer'Value (Str);
                  Known := True;
               end if;
            end;
         elsif T in Unary.Tree
           and then Unary.Tree (T).Operator in Unary.Minus_Op
         then
            Get_Static_Value (Unary.Tree (T).Operand, Value, Known);
            Value := -Value;
         elsif T in Invocation.Tree
           and then Invocation.Tree (T).Kind in
             Invocation.Operation_Call | Invocation.General_Invocation
               | Invocation.Class_Aggregate
           and then Lists.Length (Invocation.Tree (T).Operands) = 1
           and then In_Bound
         then
            --  The bounds of a derived type are converted to that type
            Get_Static_Value
              (Lists.Nth_Element (Invocation.Tree (T).Operands, 1), Value,
               Known);
         elsif Is_Last_Check (OT) then
            Get_Static_Value
              (Lists.Nth_Element (Invocation.Tree (T).Operands, 1), Value,
               Known, In_Bound);
         elsif T in Property.Tree
           and then Not_Null (Property.Tree (T).Operand)
           and then Tree_Ptr_Of (Property.Tree (T).Operand).all in
             Identifier.Tree
           and then Ada.Characters.Handling.To_Lower
             (Strings.To_String
                (Identifier.Tree
                   (Tree_Ptr_Of (Property.Tree (T).Operand).all).Str)) =
                     "integer"
         then
            declare
               Attribute : constant String := Strings.To_String
                 (Identifier.Tree
                    (Tree_Ptr_Of (Property.Tree (T).Property_Id).all).Str);
            begin
               Known := Attribute in "@First" | "@Last";
               Value :=
                 (if Attribute = "@Last" then Long_Long_Integer'Last
                  else Long_Long_Integer'First + 1);
               --  The smallest Univ_Integer stands for null
            end;
         end if;
      end;
   end Get_Static_Value;

   function Static_Natural
     (OT : Optional_Tree; From : Region_Ptr) return Natural is
      Name : constant Optional_Tree := Invocation.Remove_Parentheses
        (if Is_Last_Check (OT)
         then Lists.Nth_Element
           (Invocation.Tree (Tree_Ptr_Of (OT).all).Operands, 1)
         else OT);
      Value : Long_Long_Integer;
      Known : Boolean;
      Sym : Sym_Ptr;
   begin
      Get_Static_Value (Name, Value, Known);
      if Known then
         return
           (if Value in 0 .. 1000 then Natural (Value) else 0);
      elsif Tree_Ptr_Of (Name).all in Identifier.Tree | Selection.Tree then
         Sym := Name_Symbol (Name, From);
         if Sym /= null and then Sym.Kind = Object_Sym_Kind
           and then Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
           and then Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Is_Const
         then
            declare
               Decl : Obj_Decl.Tree renames
                 Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all);
            begin
               return
                 (if Is_Null (Decl.Obj_Value) then 0
                  else Static_Natural (Decl.Obj_Value, Sym.Enclosing_Region));
            end;
         end if;
      end if;
      return 0;
   end Static_Natural;

   function Always_In_Range (Value : Optional_Tree; Sym : Sym_Ptr)
     return Boolean is
      Val, Low, High : Long_Long_Integer;
      Known, Low_Known, High_Known : Boolean;
      Next : Sym_Ptr := Sym;

      function Initial_Value (Const : Sym_Ptr) return Optional_Tree is
        (if Const /= null and then Not_Null (Const.Definition)
           and then Tree_Ptr_Of (Const.Definition).all in Obj_Decl.Tree
         then Obj_Decl.Tree (Tree_Ptr_Of (Const.Definition).all).Obj_Value
         else Null_Optional_Tree);
   begin
      Get_Static_Value (Value, Val, Known);
      if not Known then
         return False;
      end if;
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null
           or else not Is_Strict_Ada_Region (Next.Enclosing_Region)
           or else Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Type_Decl.Tree;
         if Hidden (Next, "First") /= null
           or else Hidden (Next, "Last") /= null
         then
            Get_Static_Value
              (Initial_Value (Hidden (Next, "First")), Low, Low_Known,
               In_Bound => True);
            Get_Static_Value
              (Initial_Value (Hidden (Next, "Last")), High, High_Known,
               In_Bound => True);
            return Low_Known and then High_Known
              and then Val in Low .. High;
         end if;
         declare
            Def : constant Optional_Tree := Type_Decl.Tree
              (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
         begin
            if Not_Null (Def)
              and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
            then
               if not Has_Numeric_Range (Next) then
                  return False;
               end if;
               declare
                  Actual : constant Optional_Tree := Lists.Nth_Element
                    (Invocation.Tree (Tree_Ptr_Of (Qualified_Name.Tree
                       (Tree_Ptr_Of (Def).all).Prefix).all).Operands, 1);
               begin
                  if not Is_Interval (Actual) then
                     return False;
                  end if;
                  Get_Static_Value
                    (Binary.Tree (Tree_Ptr_Of (Actual).all).Left_Operand,
                     Low, Low_Known);
                  Get_Static_Value
                    (Binary.Tree (Tree_Ptr_Of (Actual).all).Right_Operand,
                     High, High_Known);
                  return Low_Known and then High_Known
                    and then Val in Low .. High;
               end;
            end if;
         end;
         Next := Parent (Next);
      end loop;
      return False;
   end Always_In_Range;

   function Nth_Component (Rec : Sym_Ptr; N : Positive) return Sym_Ptr is
   --  Return the symbol of the Nth component of record type Rec, or null
      Next : Sym_Ptr := Rec;
      Module : Sym_Ptr;
      Count : Natural := 0;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Module := Lookup_In_Region (Next.Enclosing_Region, Next.Str);
         while Module /= null loop
            if Module.Kind = Module_Sym_Kind
              and then Module.Nested_Region /= null
            then
               for J in 1 .. Num_Symbols_In_Region (Module.Nested_Region)
               loop
                  declare
                     Comp : constant Sym_Ptr :=
                       Nth_Symbol_In_Region (Module.Nested_Region, J);
                  begin
                     if Comp.Kind in Object_Sym_Kind | Component_Sym_Kind then
                        Count := Count + 1;
                        if Count = N then
                           return Comp;
                        end if;
                     end if;
                  end;
               end loop;
               return null;
            end if;
            Module := Next_Homonym_In_Region (Module);
         end loop;
         Next := Parent (Next);
      end loop;
      return null;
   end Nth_Component;

   procedure Check_Components
     (Agg : in out Invocation.Tree; Sym : Sym_Ptr; From : Region_Ptr) is
   --  Add range checks to the component values of a record aggregate
      Operands : Lists.List;
      Comp : Sym_Ptr;
   begin
      for I in 1 .. Lists.Length (Agg.Operands) loop
         declare
            Opnd : constant Optional_Tree :=
              Lists.Nth_Element (Agg.Operands, I);
         begin
            if Is_Null (Opnd) then
               Lists.Append (Operands, Opnd);
            elsif Tree_Ptr_Of (Opnd).all in Reference.Tree then
               declare
                  Ref : Reference.Tree renames
                    Reference.Tree (Tree_Ptr_Of (Opnd).all);
               begin
                  if Not_Null (Ref.Key) then
                     Comp := Component (Sym, Ref.Key);
                     if Comp /= null then
                        Ref.Referent :=
                          Checked_Component (Ref.Referent, Comp, From);
                     end if;
                  end if;
               end;
               Lists.Append (Operands, Opnd);
            else
               Comp := Nth_Component (Sym, I);
               Lists.Append
                 (Operands,
                  (if Comp = null then Opnd
                   else Checked_Component (Opnd, Comp, From)));
            end if;
         end;
      end loop;
      Agg.Operands := Operands;
   end Check_Components;

   function Same_Literal (Left, Right : String) return Boolean is
   --  Return True if the names are the same.  Case matters only for
   --  character literals, which are like #'A' here.
     (Left = Right
      or else (Left'Length > 1 and then Left (Left'First + 1) /= '''
               and then To_Lower (Left) =
                 To_Lower (Right)));

   function Has_Choice (Key : Optional_Tree; Name : String) return Boolean is
   --  Return True if Name is one of the choices in Key
     (Not_Null (Key)
      and then
        (if Tree_Ptr_Of (Key).all in Identifier.Tree
         then To_Lower (Sym_Name (Identifier.Tree (Tree_Ptr_Of (Key).all))) =
           To_Lower (Name)
         elsif Tree_Ptr_Of (Key).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (Key).all).Operator =
             Binary.Combine_Op
         then Has_Choice
           (Binary.Tree (Tree_Ptr_Of (Key).all).Left_Operand, Name)
           or else Has_Choice
             (Binary.Tree (Tree_Ptr_Of (Key).all).Right_Operand, Name)
         else False));

   function Literal_Position (Sym : Sym_Ptr; Name : String)
     return Integer is
   --  Return the position of an enumeration literal of the type Sym, or -1
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Sym_Name (Next) = "Boolean" and then To_Lower (Name) = "false" then
            return 0;
         elsif Sym_Name (Next) = "Boolean" and then To_Lower (Name) = "true"
         then
            return 1;
         elsif Sym_Name (Next) = "Character" then
            return (if Name'Length = 3 and then Name (Name'First) = '''
                    then Character'Pos (Name (Name'First + 1)) else -1);
         end if;
         exit when Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Type_Decl.Tree;
         declare
            Def : constant Optional_Tree := Type_Decl.Tree
              (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
         begin
            if Not_Null (Def)
              and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
              and then Tree_Ptr_Of (Qualified_Name.Tree
                (Tree_Ptr_Of (Def).all).Prefix).all in Invocation.Tree
            then
               declare
                  Actuals : constant Lists.List := Invocation.Tree
                    (Tree_Ptr_Of (Qualified_Name.Tree
                       (Tree_Ptr_Of (Def).all).Prefix).all).Operands;
                  Actual : constant Optional_Tree :=
                    (if Lists.Is_Empty (Actuals) then Null_Optional_Tree
                     else Lists.Nth_Element (Actuals, 1));
               begin
                  if Not_Null (Actual)
                    and then Tree_Ptr_Of (Actual).all in Invocation.Tree
                  then
                     declare
                        Literals : constant Lists.List := Invocation.Tree
                          (Tree_Ptr_Of (Actual).all).Operands;
                     begin
                        for J in 1 .. Lists.Length (Literals) loop
                           if To_Lower (Subtree_Image
                                (Lists.Nth_Element (Literals, J))) =
                             '#' & (if Name'Length = 3
                                      and then Name (Name'First) = '''
                                    then Name else To_Lower (Name))
                             or else Subtree_Image
                               (Lists.Nth_Element (Literals, J)) = '#' & Name
                           then
                              return J - 1;
                           end if;
                        end loop;
                     end;
                  end if;
                  return -1;
               end;
            end if;
         end;
         Next := Parent (Next);
      end loop;
      return -1;
   end Literal_Position;

   procedure Get_Discrete_Value
     (OT : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr;
      Value : out Long_Long_Integer; Known : out Boolean)
   is
   --  Set Known if OT is a static expression of the discrete type Sym that
   --  is simple enough, with Value being its position
      Its_Sym : Sym_Ptr;
   begin
      Get_Static_Value (OT, Value, Known);
      if Known or else Is_Null (OT) then
         return;
      end if;
      if Tree_Ptr_Of (OT).all in Invocation.Tree then
         declare
            T : Invocation.Tree renames
              Invocation.Tree (Tree_Ptr_Of (OT).all);
            Image : constant String := Subtree_Image (T.Prefix);
         begin
            --  Skip parentheses, a qualification, or a range check
            if not Lists.Is_Empty (T.Operands)
              and then
                (if T.Kind = Invocation.Class_Aggregate
                 then Lists.Length (T.Operands) = 1
                 else Image'Length > 13
                   and then Image (Image'Last - 12 .. Image'Last) =
                     """check_range""")
              and then Tree_Ptr_Of (Lists.Nth_Element (T.Operands, 1)).all
                not in Reference.Tree
            then
               Get_Discrete_Value
                 (Lists.Nth_Element (T.Operands, 1), Sym, From, Value, Known);
            end if;
         end;
         return;
      elsif Tree_Ptr_Of (OT).all in Selection.Tree
        and then Tree_Ptr_Of (Selection.Tree
          (Tree_Ptr_Of (OT).all).Selector).all in Identifier.Tree
      then
         Value := Long_Long_Integer (Literal_Position
           (Sym, Sym_Name (Identifier.Tree (Tree_Ptr_Of
             (Selection.Tree (Tree_Ptr_Of (OT).all).Selector).all))));
      elsif Tree_Ptr_Of (OT).all in Identifier.Tree then
         declare
            Name : constant String :=
              Sym_Name (Identifier.Tree (Tree_Ptr_Of (OT).all));
         begin
            Value := Long_Long_Integer (Literal_Position
              (Sym, (if Name'Length > 1
                       and then Name (Name'First) in '#' | '!'
                     then Name (Name'First + 1 .. Name'Last) else Name)));
         end;
      else
         Value := Long_Long_Integer
           (Literal_Position (Sym, Subtree_Image (OT)));
      end if;
      Known := Value >= 0;
      if not Known
        and then Tree_Ptr_Of (OT).all in Identifier.Tree | Selection.Tree
      then
         Its_Sym := Name_Symbol (OT, From);
         if Its_Sym /= null and then Its_Sym.Kind = Object_Sym_Kind
           and then Not_Null (Its_Sym.Definition)
           and then Tree_Ptr_Of (Its_Sym.Definition).all in Obj_Decl.Tree
           and then Obj_Decl.Tree
             (Tree_Ptr_Of (Its_Sym.Definition).all).Is_Const
         then
            Get_Discrete_Value
              (Obj_Decl.Tree (Tree_Ptr_Of (Its_Sym.Definition).all).Obj_Value,
               Sym, Its_Sym.Enclosing_Region, Value, Known);
         end if;
      end if;
   end Get_Discrete_Value;

   function Without_Integer (Interval : Optional_Tree) return Optional_Tree is
   --  Return a copy of a range.  The parser adds "Standard.Integer" to
   --  a range of literals, but an index might have another type.
      Result : constant Optional_Tree := Unresolved_Copy (Interval);
      Low : Optional_Tree renames
        Binary.Tree (Tree_Ptr_Of (Result).all).Left_Operand;
   begin
      while Tree_Ptr_Of (Low).all in Invocation.Tree
        and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Low).all).Prefix)
        and then Subtree_Image
          (Invocation.Tree (Tree_Ptr_Of (Low).all).Prefix) in
            "Standard.Integer" | "Standard'Integer"
      loop
         --  It is added again when the iterator is visited
         Low := Unresolved_Copy (Lists.Nth_Element
           (Invocation.Tree (Tree_Ptr_Of (Low).all).Operands, 1));
      end loop;
      return Result;
   end Without_Integer;

   function Outside_Type (Sym : Sym_Ptr) return Sym_Ptr is
   --  Return the symbol of the type as declared, if Sym is the one that is
   --  used for it within its own module
      Module_Sym : constant Sym_Ptr :=
        (if Sym.Enclosing_Region = null then null
         else Sym.Enclosing_Region.Associated_Symbol);
      Next : Sym_Ptr;
      use type Strings.U_String;
   begin
      if Module_Sym /= null and then Module_Sym.Kind = Module_Sym_Kind
        and then Module_Sym.Str = Sym.Str
        and then Module_Sym.Enclosing_Region /= null
      then
         Next := Lookup_In_Region (Module_Sym.Enclosing_Region, Sym.Str);
         while Next /= null loop
            if Next.Kind = Type_Sym_Kind then
               return Next;
            end if;
            Next := Next_Homonym_In_Region (Next);
         end loop;
      end if;
      return Sym;
   end Outside_Type;

   function From_Outside
     (Choice : Optional_Tree; Region, From : Region_Ptr) return Optional_Tree
   is
   --  Return a copy of a choice of a variant for use in From.  Its names are
   --  visible in Region, but perhaps not in From.
      Its_Pos : constant Position := Find_Source_Pos (Choice);
      Named : Sym_Ptr;
   begin
      if Is_Null (Choice) then
         return Choice;
      elsif Tree_Ptr_Of (Choice).all in Binary.Tree then
         declare
            T : Binary.Tree renames Binary.Tree (Tree_Ptr_Of (Choice).all);
         begin
            return Binary.Make
              (Operator => T.Operator,
               Left_Operand => From_Outside (T.Left_Operand, Region, From),
               Right_Operand => From_Outside (T.Right_Operand, Region, From),
               Source_Pos => Its_Pos);
         end;
      elsif Tree_Ptr_Of (Choice).all in Identifier.Tree | Selection.Tree then
         Named := Name_Symbol (Choice, Region);
         if Named /= null
           and then Named.Kind in Type_Sym_Kind | Object_Sym_Kind
         then
            return Reference_To (Named, From, Its_Pos);
         end if;
      end if;
      return Unresolved_Copy (Choice);
   end From_Outside;

   function Presence_For_Object
     (Cond : Optional_Tree; Object_Name : String; Region, From : Region_Ptr;
      Pos : Position) return Optional_Tree is
   --  Return a copy of the condition for the presence of a component in
   --  which the discriminants are those of the object.  The component is
   --  declared in Region.
   begin
      if Tree_Ptr_Of (Cond).all in Unary.Tree then
         return Unary.Make
           (Operator => Unary.Tree (Tree_Ptr_Of (Cond).all).Operator,
            Operand => Presence_For_Object
              (Unary.Tree (Tree_Ptr_Of (Cond).all).Operand, Object_Name,
               Region, From, Pos));
      elsif Tree_Ptr_Of (Cond).all in Binary.Tree then
         declare
            T : Binary.Tree renames Binary.Tree (Tree_Ptr_Of (Cond).all);
         begin
            return Binary.Make
              (Operator => T.Operator,
               Left_Operand => Presence_For_Object
                 (T.Left_Operand, Object_Name, Region, From, Pos),
               Right_Operand =>
                 (if T.Operator = Binary.In_Op
                  then From_Outside (T.Right_Operand, Region, From)
                  else Presence_For_Object
                    (T.Right_Operand, Object_Name, Region, From, Pos)),
               Source_Pos => Pos);
         end;
      else
         return Selection.Make
           (Prefix => Id (Object_Name, Pos),
            Selector => Unresolved_Copy (Cond));
      end if;
   end Presence_For_Object;

   function Is_Specified_Component (Its_Type : Sym_Ptr; Name : String)
     return Boolean is
   --  Return True if Its_Type has a function T@Init, in which the value of
   --  the component Name is not just the default value of its subtype
      Init : constant Sym_Ptr := Hidden (Its_Type, "Init");
      Value : Optional_Tree;
   begin
      if Init = null or else Is_Null (Init.Definition)
        or else Tree_Ptr_Of (Init.Definition).all not in Operation.Tree
      then
         return False;
      end if;
      Value := Operation.Tree (Tree_Ptr_Of (Init.Definition).all).Statements;
      if Is_Null (Value)
        or else Tree_Ptr_Of (Value).all not in Invocation.Tree
      then
         return False;
      end if;
      declare
         Items : constant Lists.List :=
           Invocation.Tree (Tree_Ptr_Of (Value).all).Operands;
      begin
         for I in 1 .. Lists.Length (Items) loop
            Value := Lists.Nth_Element (Items, I);
            if Tree_Ptr_Of (Value).all in Reference.Tree
              and then To_Lower (Subtree_Image
                (Reference.Tree (Tree_Ptr_Of (Value).all).Key)) =
                  To_Lower (Name)
            then
               Value := Reference.Tree (Tree_Ptr_Of (Value).all).Referent;
               if Not_Null (Value)
                 and then Tree_Ptr_Of (Value).all in Conditional.Tree
               then
                  --  A component of a variant
                  Value := Conditional.Tree
                    (Tree_Ptr_Of (Value).all).Then_Part;
               end if;
               return Not_Null (Value)
                 and then Subtree_Image (Value) /= "null"
                 and then
                   (Tree_Ptr_Of (Value).all not in Property.Tree
                    or else Subtree_Image (Property.Tree
                      (Tree_Ptr_Of (Value).all).Property_Id) /= "@Default");
            end if;
         end loop;
      end;
      return False;
   end Is_Specified_Component;

   function Presence_Check
     (Comp : Sym_Ptr; Object_Name : String; From : Region_Ptr; Pos : Position)
      return Optional_Tree is

      function Its_Type return Optional_Tree is
        (Selection.Make
           (Prefix => Id ("Standard", Pos), Selector => Id ("Boolean", Pos)));

      function Its_True return Optional_Tree is
        (Qualified (Its_Type, Id ("#True", Pos), Pos));
   begin
      if Is_Null (Comp.Definition)
        or else Tree_Ptr_Of (Comp.Definition).all not in Obj_Decl.Tree
        or else Is_Null
          (Obj_Decl.Tree (Tree_Ptr_Of (Comp.Definition).all).Presence)
      then
         return Null_Optional_Tree;
      end if;
      return Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Qualified_Name.Make
           (Prefix => Its_Type, Id => Id ("""check_range""", Pos)),
         Operands => Lists.Make
           ((Presence_For_Object
               (Obj_Decl.Tree (Tree_Ptr_Of (Comp.Definition).all).Presence,
                Object_Name, Comp.Enclosing_Region, From, Pos),
             Its_True, Its_True)),
         Source_Pos => Pos);
   end Presence_Check;

   procedure Expand_Delta_Aggregate
     (Sym : Sym_Ptr; Is_Class_Wide, Is_Bracketed : Boolean;
      Base : Optional_Tree; Items : Lists.List;
      From : Region_Ptr; Pos : Position;
      Result : out Optional_Tree;
      Problem : out Strings.U_String; Place : out Position)
   is
      Object_Name : constant String := "D@1";

      Its_Type : constant Sym_Ptr := Declared_Type (Sym);
      Whole_Type : constant Sym_Ptr :=
        Outside_Type (if Its_Type = null then Sym else Its_Type);
      Prologue : Lists.List;
      Used : array (1 .. 1000) of Boolean := (others => False);
      Failed : Boolean := False;

      procedure Fail (Message : String; Where : Optional_Tree) is
      --  Remember the first problem
      begin
         if not Failed then
            Failed := True;
            Problem := Strings.String_Lookup (Message);
            Place := Find_Source_Pos (Where);
         end if;
      end Fail;

      procedure Assign (Target, Value : Optional_Tree) is
      begin
         Lists.Append (Prologue, Assign_Stmt.Make
           (Assign_Operator => Assign_Stmt.Assign_Op,
            LHS => Target,
            RHS => Unresolved_Copy (Value)));
      end Assign;

      ------------- Records -------------

      function Presence (Comp : Sym_Ptr) return Optional_Tree is
        (if Tree_Ptr_Of (Comp.Definition).all in Obj_Decl.Tree
         then Obj_Decl.Tree (Tree_Ptr_Of (Comp.Definition).all).Presence
         else Null_Optional_Tree);

      function In_Different_Variants
        (Left, Right : Optional_Tree) return Boolean is
      --  Left and Right are conditions for the presence of components.  Those
      --  for nested variants are joined by "and then", the outer one first.
         function Is_Nested (Cond : Optional_Tree) return Boolean is
           (Tree_Ptr_Of (Cond).all in Binary.Tree
            and then Binary.Tree (Tree_Ptr_Of (Cond).all).Operator =
              Binary.And_Then_Op);
         function Outer (Cond : Optional_Tree) return Optional_Tree is
           (if Is_Nested (Cond)
            then Binary.Tree (Tree_Ptr_Of (Cond).all).Left_Operand
            else Cond);
         function Inner (Cond : Optional_Tree) return Optional_Tree is
           (if Is_Nested (Cond)
            then Binary.Tree (Tree_Ptr_Of (Cond).all).Right_Operand
            else Null_Optional_Tree);
      begin
         return Not_Null (Left) and then Not_Null (Right)
           and then
             (Subtree_Image (Outer (Left)) /= Subtree_Image (Outer (Right))
              or else In_Different_Variants (Inner (Left), Inner (Right)));
      end In_Different_Variants;

      Num_Checks : Natural := 0;

      function Image (N : Natural) return String is
         Img : constant String := N'Image;
      begin
         return Img (Img'First + 1 .. Img'Last);
      end Image;

      procedure Check_Presence (Comp : Sym_Ptr; Where : Optional_Tree) is
      --  Append a declaration whose value raises Constraint_Error unless the
      --  object has the component
         Its_Pos : constant Position := Find_Source_Pos (Where);
      begin
         Num_Checks := Num_Checks + 1;
         Lists.Append (Prologue, Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Ptr_Of
              (Id ("Check@" & Image (Num_Checks), Its_Pos)).all),
            Is_Var => False,
            Is_Const => True,
            Is_Ref => False,
            Is_Optional => False,
            Obj_Type => Selection.Make
              (Prefix => Id ("Standard", Its_Pos),
               Selector => Id ("Boolean", Its_Pos)),
            Obj_Value => Presence_Check (Comp, Object_Name, From, Its_Pos)));
      end Check_Presence;

      function Is_Discriminant (Name : String) return Boolean is
         Constrain : constant Sym_Ptr := Find (Whole_Type, "Constrain");
      begin
         if Constrain = null or else Is_Null (Constrain.Definition)
           or else Tree_Ptr_Of (Constrain.Definition).all
             not in Operation.Tree
         then
            return False;
         end if;
         declare
            Params : Lists.List renames Operation.Tree
              (Tree_Ptr_Of (Constrain.Definition).all).Operation_Inputs;
         begin
            return
              (for some I in 1 .. Lists.Length (Params) =>
                 Tree_Ptr_Of (Lists.Nth_Element (Params, I)).all
                   in Param_Decl.Tree
                 and then To_Lower (Subtree_Image (Param_Decl.Tree
                   (Tree_Ptr_Of (Lists.Nth_Element (Params, I)).all).Name)) =
                      To_Lower (Name));
         end;
      end Is_Discriminant;

      function Component_Index (Comp : Sym_Ptr) return Natural is
      begin
         for I in Used'Range loop
            declare
               Next : constant Sym_Ptr := Nth_Component (Whole_Type, I);
            begin
               exit when Next = null;
               if Next = Comp then
                  return I;
               end if;
            end;
         end loop;
         return 0;
      end Component_Index;

      procedure Update_Components
        (Choice, Value : Optional_Tree; First : in out Sym_Ptr) is
      --  Assign Value to the components that Choice names.  First is the
      --  first one of the association.
      begin
         if Tree_Ptr_Of (Choice).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
             Binary.Combine_Op
         then
            Update_Components
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand, Value,
               First);
            Update_Components
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand, Value,
               First);
            return;
         elsif Tree_Ptr_Of (Choice).all not in Identifier.Tree then
            Fail ("Name of a component expected in a delta aggregate for "
                  & "a record", Choice);
            return;
         end if;
         declare
            Name : constant String :=
              Sym_Name (Identifier.Tree (Tree_Ptr_Of (Choice).all));
            Comp : constant Sym_Ptr := Component (Whole_Type, Choice);
            Index : constant Natural :=
              (if Comp = null then 0 else Component_Index (Comp));
         begin
            if Index = 0 then
               Fail ("""" & Name & """ is not a component of type "
                     & Sym_Name (Whole_Type), Choice);
            elsif Is_Discriminant (Name) then
               Fail ("Discriminant """ & Name
                     & """ is not permitted in a delta aggregate", Choice);
            elsif Used (Index) then
               Fail ("Component """ & Name & """ is given twice", Choice);
            else
               for I in Used'Range loop
                  if Used (I) and then In_Different_Variants
                    (Presence (Nth_Component (Whole_Type, I)),
                     Presence (Comp))
                  then
                     Fail ("Components """
                           & Sym_Name (Nth_Component (Whole_Type, I))
                           & """ and """ & Name
                           & """ belong to different variants", Choice);
                  end if;
               end loop;
               Used (Index) := True;
               if First = null then
                  First := Comp;
               elsif Symbol_Type (First) /= null
                 and then Symbol_Type (Comp) /= null
                 and then Declared_Type (Symbol_Type (First)) /=
                   Declared_Type (Symbol_Type (Comp))
               then
                  Fail ("Components """ & Sym_Name (First) & """ and """
                        & Name & """ must have the same type", Choice);
               end if;
               if Not_Null (Presence (Comp)) then
                  Check_Presence (Comp, Choice);
               end if;
               Assign
                 (Selection.Make
                    (Prefix => Id (Object_Name, Pos),
                     Selector => Id (Name, Find_Source_Pos (Choice))),
                  Value);
            end if;
         end;
      end Update_Components;

      ------------- Arrays -------------

      Index : constant Sym_Ptr := Find (Whole_Type, "Index_1");
      Index_Base : constant Sym_Ptr :=
        (if Index = null then null else Base_Subtype (Index));
      Loop_Type : constant Sym_Ptr :=
        (if Index_Base = null then Index else Index_Base);

      procedure Update_Range
        (Low, High : Optional_Tree; Param : String; Value : Optional_Tree) is
      --  Append a loop that assigns Value to the components Low .. High.
      --  Value can use the loop parameter Param.
         Iter : constant Optional_Tree := Iterator.Make
           (Kind => Iterator.Set_Iterator,
            Name => Id (Param, Pos),
            Is_Ref => False,
            Obj_Type => Reference_To (Loop_Type, From, Pos),
            Obj_Value => Interval
              (Qualified
                 (Reference_To (Loop_Type, From, Pos), Low,
                  Find_Source_Pos (Low)),
               High, Find_Source_Pos (Low)));
      begin
         Iterator.Add_Direction (Iter, For_Loop_Construct.Forward_Str);
         Lists.Append (Prologue, For_Loop_Construct.Make
           (Source_Pos => Pos,
            Kind => For_Loop_Construct.For_Loop_Statement,
            Iterators => Lists.Make ((1 => Iter)),
            Filter => Lists.Empty_List,
            Loop_Body => Assign_Stmt.Make
              (Assign_Operator => Assign_Stmt.Assign_Op,
               LHS => Invocation.Make
                 (Kind => Invocation.General_Invocation,
                  Prefix => Id (Object_Name, Pos),
                  Operands => Lists.Make ((1 => Id (Param, Pos))),
                  Source_Pos => Find_Source_Pos (Low)),
               RHS => Unresolved_Copy (Value)),
            Direction => Strings.Null_U_String,
            End_With_Values => Null_Optional_Tree,
            Check_Label => False,
            Label => Null_Optional_Tree));
      end Update_Range;

      procedure Update_Elements
        (Choice, Value : Optional_Tree; Param : String := "") is
      --  Assign Value to the components with an index in Choice.  Value
      --  can use Param for the index, unless that is empty.
         Choice_Sym : Sym_Ptr;
         Name : constant String := (if Param = "" then "K@" else Param);
      begin
         if Tree_Ptr_Of (Choice).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
             Binary.Combine_Op
         then
            Update_Elements
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand, Value,
               Param);
            Update_Elements
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand, Value,
               Param);
         elsif Is_Interval (Choice) then
            declare
               Bounds : constant Optional_Tree := Without_Integer (Choice);
            begin
               Update_Range
                 (Binary.Tree (Tree_Ptr_Of (Bounds).all).Left_Operand,
                  Binary.Tree (Tree_Ptr_Of (Bounds).all).Right_Operand,
                  Name, Value);
            end;
         else
            Choice_Sym := Type_Symbol (Choice, From);
            if Choice_Sym /= null then
               Update_Range
                 (Bound_Or_Base (Choice_Sym, "First", From, Pos),
                  Bound_Or_Base (Choice_Sym, "Last", From, Pos),
                  Name, Value);
            elsif Param /= "" then
               Update_Range
                 (Unresolved_Copy (Choice), Unresolved_Copy (Choice),
                  Name, Value);
            else
               Assign
                 (Invocation.Make
                    (Kind => Invocation.General_Invocation,
                     Prefix => Id (Object_Name, Pos),
                     Operands => Lists.Make
                       ((1 => Qualified
                           (Reference_To (Loop_Type, From, Pos), Choice,
                            Find_Source_Pos (Choice)))),
                     Source_Pos => Find_Source_Pos (Choice)),
                  Value);
            end if;
         end if;
      end Update_Elements;

      Is_An_Array : constant Boolean := Is_Array (Whole_Type);
   begin  --  Expand_Delta_Aggregate
      Result := Null_Optional_Tree;
      Problem := Strings.Null_U_String;
      Place := Pos;

      if Is_An_Array then
         if Find (Whole_Type, "Row") /= null then
            Fail ("A delta aggregate must have a type with one dimension",
                  Base);
         end if;
      elsif not Is_Record (Whole_Type) then
         Fail ("The type of a delta aggregate must be a record or an array",
               Base);
      elsif Is_Bracketed then
         Fail ("A delta aggregate for a record must have parentheses", Base);
      end if;

      if not Failed then
         Lists.Append (Prologue, Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Ptr_Of (Id (Object_Name, Pos)).all),
            Is_Var => True,
            Is_Const => False,
            Is_Ref => False,
            Is_Optional => False,
            Obj_Type =>
              (if Is_Class_Wide
               then Qualifier.Qualify
                 (Qualifiers =>
                    (Qualifier.Is_Polymorphic => True, others => False),
                  Operand => Reference_To (Whole_Type, From, Pos))
               else Reference_To (Whole_Type, From, Pos)),
            Obj_Value => Unresolved_Copy (Base)));

         for I in 1 .. Lists.Length (Items) loop
            declare
               Item : constant Optional_Tree := Lists.Nth_Element (Items, I);
               First : Sym_Ptr := null;
            begin
               if Is_Null (Item) then
                  Failed := True;   --  A syntax error
               elsif Tree_Ptr_Of (Item).all in Reference.Tree then
                  declare
                     Ref : Reference.Tree renames
                       Reference.Tree (Tree_Ptr_Of (Item).all);
                  begin
                     if Is_Null (Ref.Key) or else Is_Null (Ref.Referent) then
                        Failed := True;
                     elsif Is_An_Array then
                        Update_Elements (Ref.Key, Ref.Referent);
                     else
                        Update_Components (Ref.Key, Ref.Referent, First);
                     end if;
                  end;
               elsif Tree_Ptr_Of (Item).all in For_Loop_Construct.Tree
                 and then Is_An_Array
               then
                  declare
                     T : For_Loop_Construct.Tree renames
                       For_Loop_Construct.Tree (Tree_Ptr_Of (Item).all);
                     Iter : Iterator.Tree renames Iterator.Tree
                       (Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, 1)).all);
                     use type Iterator.Iterator_Kind_Enum;
                  begin
                     if Iter.Kind = Iterator.Each_Value
                       or else Not_Null (T.Filter)
                     then
                        Fail ("Not yet supported: an iterator in a delta "
                              & "aggregate", Item);
                     else
                        Update_Elements
                          (Iter.Obj_Value, T.Loop_Body,
                           Param => Subtree_Image (Iter.Name));
                     end if;
                  end;
               else
                  Fail ("""=>"" expected in a delta aggregate", Item);
               end if;
            end;
         end loop;
      end if;

      if not Failed then
         Result := For_Loop_Construct.Make_Declare
           (Prologue => Prologue,
            Value => Id (Object_Name, Pos),
            Source_Pos => Pos);
      end if;
   end Expand_Delta_Aggregate;

   procedure Expand_Record_Aggregate
     (Sym : Sym_Ptr; Agg : Invocation.Tree;
      From : Region_Ptr; Pos : Position; Result : out Optional_Tree)
   is
      Changed : Boolean := False;
      Operands : Lists.List;
      Mentioned : array (1 .. Lists.Length (Agg.Operands) + 1000) of Boolean
        := (others => False);
      Num_Comps : Natural := 0;

      type Truth is (No, Yes, Unknown);

      function Index_Of (Name : String) return Natural is
      --  Return the index of the component with the given name, or 0
      begin
         for I in 1 .. Num_Comps loop
            if To_Lower (Sym_Name (Nth_Component (Sym, I))) = To_Lower (Name)
            then
               return I;
            end if;
         end loop;
         return 0;
      end Index_Of;

      function Presence (Comp : Sym_Ptr) return Optional_Tree is
        (if Tree_Ptr_Of (Comp.Definition).all in Obj_Decl.Tree
         then Obj_Decl.Tree (Tree_Ptr_Of (Comp.Definition).all).Presence
         else Null_Optional_Tree);

      function Given_Value (Index : Positive) return Optional_Tree is
      --  Return the value that Agg has for a discriminant, which is the
      --  default value if it is given as "<>".  Discriminants come before all
      --  other components.

         function Or_Default (Value : Optional_Tree) return Optional_Tree is
            Init : constant Sym_Ptr :=
              (if Is_Box (Value) then Find (Sym, "Init") else null);
         begin
            if not Is_Box (Value) then
               return Value;
            elsif Init /= null and then Not_Null (Init.Definition)
              and then Tree_Ptr_Of (Init.Definition).all in Operation.Tree
            then
               declare
                  Inputs : constant Lists.List := Operation.Tree
                    (Tree_Ptr_Of (Init.Definition).all).Operation_Inputs;
               begin
                  if Index <= Lists.Length (Inputs)
                    and then Tree_Ptr_Of
                      (Lists.Nth_Element (Inputs, Index)).all in
                        Param_Decl.Tree
                  then
                     return Param_Decl.Tree (Tree_Ptr_Of
                       (Lists.Nth_Element (Inputs, Index)).all).Param_Default;
                  end if;
               end;
            end if;
            return Null_Optional_Tree;
         end Or_Default;
      begin
         for I in 1 .. Lists.Length (Agg.Operands) loop
            declare
               Opnd : constant Optional_Tree :=
                 Lists.Nth_Element (Agg.Operands, I);
            begin
               if Tree_Ptr_Of (Opnd).all not in Reference.Tree then
                  if I = Index then
                     return Or_Default (Opnd);
                  end if;
               elsif Is_Box (Reference.Tree (Tree_Ptr_Of (Opnd).all).Key)
                 or else Has_Choice
                 (Reference.Tree (Tree_Ptr_Of (Opnd).all).Key,
                  Sym_Name (Nth_Component (Sym, Index)))
               then
                  return Or_Default
                    (Reference.Tree (Tree_Ptr_Of (Opnd).all).Referent);
               end if;
            end;
         end loop;
         return Null_Optional_Tree;
      end Given_Value;

      function Holds (Cond : Optional_Tree) return Truth is
      --  Evaluate the condition for the presence of a component
      begin
         if Tree_Ptr_Of (Cond).all in Unary.Tree then
            return
              (case Holds (Unary.Tree (Tree_Ptr_Of (Cond).all).Operand) is
                  when No => Yes, when Yes => No, when Unknown => Unknown);
         elsif Tree_Ptr_Of (Cond).all not in Binary.Tree then
            return Unknown;
         end if;
         declare
            Bin : Binary.Tree renames Binary.Tree (Tree_Ptr_Of (Cond).all);
            Left, Right : Truth;
            Index : Natural;
            Value : Long_Long_Integer;
            Known : Boolean;
            Region : Region_Ptr;
            Its_Type : Sym_Ptr;

            function Matches (Choice : Optional_Tree) return Truth is
               Low, High : Long_Long_Integer;
               Low_Known, High_Known : Boolean;
               Its_Subtype : Sym_Ptr;
            begin
               if Tree_Ptr_Of (Choice).all in Binary.Tree then
                  declare
                     T : Binary.Tree renames
                       Binary.Tree (Tree_Ptr_Of (Choice).all);
                     L, R : Truth;
                  begin
                     if T.Operator = Binary.Combine_Op then
                        L := Matches (T.Left_Operand);
                        R := Matches (T.Right_Operand);
                        return (if L = Yes or else R = Yes then Yes
                                elsif L = No and then R = No then No
                                else Unknown);
                     elsif not Is_Interval (Choice) then
                        return Unknown;
                     end if;
                     Get_Discrete_Value
                       (T.Left_Operand, Its_Type, Region, Low, Low_Known);
                     Get_Discrete_Value
                       (T.Right_Operand, Its_Type, Region, High, High_Known);
                  end;
               else
                  Get_Discrete_Value
                    (Choice, Its_Type, Region, Low, Low_Known);
                  High := Low;
                  High_Known := Low_Known;
                  if not Low_Known then
                     Its_Subtype := Type_Symbol (Choice, Region);
                     if Its_Subtype /= null then
                        Get_Discrete_Value
                          (Bound (Its_Subtype, "First", 1, Region, Pos),
                           Its_Type, Region, Low, Low_Known);
                        Get_Discrete_Value
                          (Bound (Its_Subtype, "Last", 1, Region, Pos),
                           Its_Type, Region, High, High_Known);
                     end if;
                  end if;
               end if;
               if not Low_Known or else not High_Known then
                  return Unknown;
               end if;
               return (if Value in Low .. High then Yes else No);
            end Matches;
         begin
            if Bin.Operator = Binary.And_Then_Op then
               Left := Holds (Bin.Left_Operand);
               if Left /= Yes then
                  return Left;
               end if;
               Right := Holds (Bin.Right_Operand);
               return Right;
            elsif Bin.Operator /= Binary.In_Op
              or else Tree_Ptr_Of (Bin.Left_Operand).all not in Identifier.Tree
            then
               return Unknown;
            end if;
            Index := Index_Of
              (Sym_Name (Identifier.Tree
                 (Tree_Ptr_Of (Bin.Left_Operand).all)));
            if Index = 0 or else Is_Null (Given_Value (Index)) then
               return Unknown;
            end if;
            Its_Type := Symbol_Type (Nth_Component (Sym, Index));
            Region := Nth_Component (Sym, Index).Enclosing_Region;
            if Its_Type = null then
               return Unknown;
            end if;
            Get_Discrete_Value
              (Given_Value (Index), Its_Type, From, Value, Known);
            return (if Known then Matches (Bin.Right_Operand) else Unknown);
         end;
      end Holds;

      Present : array (1 .. 1000) of Truth := (others => Yes);

      function Nth_Present (N : Positive) return Natural is
      --  Return the index of the Nth component that exists, or 0
         Count : Natural := 0;
      begin
         for I in 1 .. Num_Comps loop
            if Present (I) = Unknown then
               return 0;
            elsif Present (I) = Yes then
               Count := Count + 1;
               if Count = N then
                  return I;
               end if;
            end if;
         end loop;
         return 0;
      end Nth_Present;

      function Has_Default (Comp : Sym_Ptr) return Boolean is
        (Tree_Ptr_Of (Comp.Definition).all in Obj_Decl.Tree
         and then Not_Null
           (Obj_Decl.Tree (Tree_Ptr_Of (Comp.Definition).all).Obj_Value));

      function First_Name_Operand (T : Trees.Tree'Class) return Positive is
      --  The first operand of T that can be the name of a discriminant:
      --  not the key of an association
        (if T in Reference.Tree then 2 else 1);

      function Last_Name_Operand (T : Trees.Tree'Class) return Natural is
      --  The last one: not the selector of a selected component
        (if T in Selection.Tree then 1 else Num_Operands (T));

      procedure Replace_Discriminants (OT : in out Optional_Tree) is
      --  Replace the names of discriminants by the values that Agg has
         Index : Natural;
         Opnd : Optional_Tree;
      begin
         if Is_Null (OT) then
            return;
         elsif Tree_Ptr_Of (OT).all in Identifier.Tree then
            Index := Index_Of
              (Sym_Name (Identifier.Tree (Tree_Ptr_Of (OT).all)));
            if Index > 0 and then Not_Null (Given_Value (Index)) then
               OT := Unresolved_Copy (Given_Value (Index));
            end if;
         else
            for I in First_Name_Operand (Tree_Ptr_Of (OT).all) ..
                     Last_Name_Operand (Tree_Ptr_Of (OT).all)
            loop
               Opnd := Nth_Operand (Tree_Ptr_Of (OT).all, I);
               Replace_Discriminants (Opnd);
               Set_Nth_Operand (Tree_Ptr_Of (OT).all, I, Opnd);
            end loop;
         end if;
      end Replace_Discriminants;

      function Is_Implicit_Default
        (Item : Optional_Tree; Comp : Sym_Ptr) return Boolean is
      --  Return True if Item, from the aggregate of T@Init, is
      --  Comp => S'@Default, where S is the name of a subtype
        (Not_Null (Item) and then Tree_Ptr_Of (Item).all in Reference.Tree
         and then Subtree_Image
           (Reference.Tree (Tree_Ptr_Of (Item).all).Key) = Sym_Name (Comp)
         and then Tree_Ptr_Of (Reference.Tree
           (Tree_Ptr_Of (Item).all).Referent).all in Property.Tree
         and then Subtree_Image (Property.Tree (Tree_Ptr_Of (Reference.Tree
           (Tree_Ptr_Of (Item).all).Referent).all).Property_Id) = "@Default"
         and then Tree_Ptr_Of (Property.Tree (Tree_Ptr_Of (Reference.Tree
           (Tree_Ptr_Of (Item).all).Referent).all).Operand).all in
             Identifier.Tree | Selection.Tree);

      function Default_From_Init (Comp : Sym_Ptr) return Optional_Tree is
      --  If Sym has discriminants, then the default values of the other
      --  components are not given in their declarations, but in the function
      --  Sym@Init, which has the discriminants as parameters.  Return the
      --  value for Comp.  Return a null tree if there is no such function,
      --  or a discriminant is not given.
         Init : constant Sym_Ptr :=
           (if Has_Discriminants (Sym) then Find (Sym, "Init") else null);
         Discrims : Lists.List;
         Is_Visible : Boolean := False;
         R : Region_Ptr := From;
         Equiv : Optional_Tree;
      begin
         if Init = null or else Is_Null (Init.Definition)
           or else Tree_Ptr_Of (Init.Definition).all not in Operation.Tree
         then
            return Null_Optional_Tree;
         end if;
         declare
            Func : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Init.Definition).all);
         begin
            for I in 1 .. Lists.Length (Func.Operation_Inputs) loop
               if I > Num_Comps or else Is_Null (Given_Value (I)) then
                  return Null_Optional_Tree;
               end if;
               Lists.Append (Discrims, Unresolved_Copy (Given_Value (I)));
            end loop;

            while R /= null and then not Is_Visible loop
               Is_Visible := R = Init.Enclosing_Region;
               R := R.Enclosing_Region;
            end loop;
            if not Is_Visible and then Not_Null (Func.Statements)
              and then Tree_Ptr_Of (Func.Statements).all in Invocation.Tree
              and then Symbol_Type (Comp) /= null
              and then
                (for some I in 1 .. Lists.Length
                   (Invocation.Tree (Tree_Ptr_Of (Func.Statements).all)
                      .Operands) =>
                   Is_Implicit_Default
                     (Lists.Nth_Element
                        (Invocation.Tree (Tree_Ptr_Of (Func.Statements).all)
                           .Operands, I), Comp))
            then
               --  The default value of its type, without creating a whole
               --  object, of which the other parts would be finalized
               Equiv := Default_Value (Symbol_Type (Comp), From, Pos);
               return (if Is_Null (Equiv) then Id ("null", Pos) else Equiv);
            elsif not Is_Visible or else Is_Null (Func.Statements)
              or else Tree_Ptr_Of (Func.Statements).all not in Invocation.Tree
            then
               --  The names in the default value might not be visible here
               return Selection.Make
                 (Prefix => Call
                    (Reference_To (Init, From, Pos), Discrims, Pos),
                  Selector => Identifier.Make (Comp.Str, Pos));
            end if;

            --  Do not evaluate the defaults of the other components
            for I in 1 .. Lists.Length
              (Invocation.Tree (Tree_Ptr_Of (Func.Statements).all).Operands)
            loop
               Equiv := Lists.Nth_Element
                 (Invocation.Tree
                    (Tree_Ptr_Of (Func.Statements).all).Operands, I);
               if Not_Null (Equiv)
                 and then Tree_Ptr_Of (Equiv).all in Reference.Tree
                 and then Subtree_Image
                   (Reference.Tree (Tree_Ptr_Of (Equiv).all).Key) =
                     Sym_Name (Comp)
               then
                  Equiv := Reference.Tree (Tree_Ptr_Of (Equiv).all).Referent;
                  if Tree_Ptr_Of (Equiv).all in Conditional.Tree
                    and then Not_Null (Presence (Comp))
                    and then
                      (for some J in 1 .. Num_Comps =>
                         Nth_Component (Sym, J) = Comp
                         and then Present (J) = Yes)
                  then
                     --  In a variant that is known to exist
                     Equiv :=
                       Conditional.Tree (Tree_Ptr_Of (Equiv).all).Then_Part;
                  end if;
                  Equiv := Unresolved_Copy (Equiv);
                  Replace_Discriminants (Equiv);
                  return Equiv;
               end if;
            end loop;
         end;
         return Null_Optional_Tree;
      end Default_From_Init;

      procedure Make_Visible (OT : in out Optional_Tree; Region : Region_Ptr)
      is
      --  Replace the names in OT, a constraint from Region, by references
      --  that can be resolved where the aggregate is
         Found : Sym_Ptr;
         Opnd : Optional_Tree;
      begin
         if Is_Null (OT) then
            return;
         elsif Tree_Ptr_Of (OT).all in Identifier.Tree then
            Found := Lookup_In_Region_Chain
              (Region, Identifier.Tree (Tree_Ptr_Of (OT).all).Str);
            if Found /= null
              and then Index_Of (Sym_Name (Found)) = 0
            then
               OT := Reference_To (Found, From, Find_Source_Pos (OT));
            end if;
         else
            for I in First_Name_Operand (Tree_Ptr_Of (OT).all) ..
                     Last_Name_Operand (Tree_Ptr_Of (OT).all)
            loop
               Opnd := Nth_Operand (Tree_Ptr_Of (OT).all, I);
               Make_Visible (Opnd, Region);
               Set_Nth_Operand (Tree_Ptr_Of (OT).all, I, Opnd);
            end loop;
         end if;
      end Make_Visible;

      function Component_Value
        (Comp : Sym_Ptr; Value : Optional_Tree; Copy : Boolean)
         return Optional_Tree is
      --  Return the value for a component.  Return a null tree to leave it
      --  out, so that it gets its default value.
         Comp_Type : constant Sym_Ptr :=
           (if Comp = null then null else Symbol_Type (Comp));
         Equiv : Optional_Tree := Value;
      begin
         if Comp = null then
            return Value;
         elsif Is_Box (Value) then
            Changed := True;
            Equiv := Default_From_Init (Comp);
            if Not_Null (Equiv) then
               return
                 (if Comp_Type = null
                    or else Is_Specified_Component
                      (Declared_Type (Sym), Sym_Name (Comp))
                  then Equiv
                  else Upheld_Default (Equiv, Comp_Type, From));
            end if;
            if Has_Default (Comp) then
               return Null_Optional_Tree;
            end if;
            Equiv :=
              (if Comp_Type = null then Null_Optional_Tree
               else Upheld_Default
                 (Default_Value (Comp_Type, From, Pos), Comp_Type, From));
            return (if Is_Null (Equiv) then Id ("null", Pos) else Equiv);
         end if;
         if Copy then
            Equiv := Unresolved_Copy (Value);
         end if;
         if Comp_Type /= null and then Is_Array (Comp_Type)
           and then not Is_Aggregate (Value)
           and then Is_Aggregate (In_Parentheses (Value))
         then
            Changed := True;
            return Component_Value (Comp, In_Parentheses (Value), Copy);
         end if;
         if Comp_Type /= null and then Is_Array (Comp_Type)
           and then Is_Aggregate (Value)
           and then Is_Null
             (Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix)
           and then Not_Null (Bound (Comp_Type, "First", 1, From, Pos))
         then
            Changed := True;
            Equiv := Unresolved_Copy (Value);
            Invocation.Tree (Tree_Ptr_Of (Equiv).all).Prefix :=
              Reference_To (Comp_Type, From, Pos);
         elsif Comp_Type /= null and then Designated_Type (Comp_Type) = null
           and then
             (Agg.Is_Written
              or else
                (Is_Array (Comp_Type) and then Is_Aggregate (Value)
                 and then Is_Null
                   (Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix)
                 and then Has_Others (Value)))
              --  T@Init applies the constraints itself
           and then not
             (Tree_Ptr_Of (Value).all in Invocation.Tree
              and then Not_Null
                (Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix)
              and then Tree_Ptr_Of (Invocation.Tree
                (Tree_Ptr_Of (Value).all).Prefix).all in Invocation.Tree)
                 --  This has been done already
           and then Tree_Ptr_Of (Comp.Definition).all in Obj_Decl.Tree
           and then Not_Null
             (Obj_Decl.Tree (Tree_Ptr_Of (Comp.Definition).all).Constraint)
         then
            --  The bounds or discriminants depend on the discriminants.  The
            --  value has to fit, and the bounds of an array are converted.
            declare
               Constrained : Optional_Tree := Unresolved_Copy
                 (Obj_Decl.Tree
                    (Tree_Ptr_Of (Comp.Definition).all).Constraint);
            begin
               Make_Visible (Constrained, Comp.Enclosing_Region);
               Replace_Discriminants (Constrained);
               Invocation.Tree (Tree_Ptr_Of (Constrained).all).Prefix :=
                 Reference_To (Comp_Type, From, Pos);
               Changed := True;
               Equiv := Invocation.Make
                 (Kind => Invocation.Class_Aggregate,
                  Prefix => Constrained,
                  Operands => Lists.Make ((1 => Unresolved_Copy (Value))),
                  Source_Pos => Pos);
            end;
         end if;
         return Equiv;
      end Component_Value;

      procedure Add_Choice
        (Choice, Value : Optional_Tree; Copy : Boolean) is
      --  Append Choice => Value to Operands
         Comp : Sym_Ptr;
         New_Value : Optional_Tree;
         Index : Natural := 0;
      begin
         if Tree_Ptr_Of (Choice).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
             Binary.Combine_Op
         then
            Changed := True;
            Add_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand, Value,
               Copy => True);
            Add_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand, Value,
               Copy => True);
            return;
         end if;
         Comp := Component (Sym, Choice);
         for I in 1 .. Num_Comps loop
            if Nth_Component (Sym, I) = Comp then
               Index := I;
            end if;
         end loop;
         if Index > 0 then
            Mentioned (Index) := True;
         end if;
         New_Value := Component_Value (Comp, Value, Copy);
         if Not_Null (New_Value) then
            Lists.Append (Operands, Reference.Make
              (Key => Choice, Referent => New_Value));
         end if;
      end Add_Choice;

      procedure Add_Component (Index : Positive; Value : Optional_Tree) is
      --  Append the value that "others" gives to a component, unless it is
      --  the default
         New_Value : constant Optional_Tree := Component_Value
           (Nth_Component (Sym, Index), Value, Copy => True);
      begin
         if Not_Null (New_Value) then
            Lists.Append (Operands, Reference.Make
              (Key => Identifier.Make (Nth_Component (Sym, Index).Str, Pos),
               Referent => New_Value));
         end if;
      end Add_Component;
   begin
      Result := Null_Optional_Tree;
      while Num_Comps < 1000
        and then Nth_Component (Sym, Num_Comps + 1) /= null
      loop
         Num_Comps := Num_Comps + 1;
      end loop;
      for I in 1 .. Num_Comps loop
         if Not_Null (Presence (Nth_Component (Sym, I))) then
            Present (I) := Holds (Presence (Nth_Component (Sym, I)));
         end if;
      end loop;

      for I in 1 .. Lists.Length (Agg.Operands) loop
         declare
            Opnd : constant Optional_Tree :=
              Lists.Nth_Element (Agg.Operands, I);
         begin
            if Is_Null (Opnd) then
               return;
            elsif Tree_Ptr_Of (Opnd).all not in Reference.Tree then
               declare
                  Index : constant Natural := Nth_Present (I);
                  Value : Optional_Tree := Opnd;
               begin
                  if Index > 0 then
                     Mentioned (Index) := True;
                     Value := Component_Value
                       (Nth_Component (Sym, Index), Opnd, Copy => False);
                  end if;
                  if Index > I then
                     --  This follows a component that does not exist
                     Changed := True;
                     if Not_Null (Value) then
                        Value := Reference.Make
                          (Key => Identifier.Make
                             (Nth_Component (Sym, Index).Str, Pos),
                           Referent => Value);
                     end if;
                  end if;
                  if Not_Null (Value) then
                     Lists.Append (Operands, Value);
                  end if;
               end;
            else
               declare
                  Ref : Reference.Tree renames
                    Reference.Tree (Tree_Ptr_Of (Opnd).all);
               begin
                  if Is_Null (Ref.Key) then
                     return;
                  elsif not Is_Box (Ref.Key) then
                     Add_Choice (Ref.Key, Ref.Referent, Copy => False);
                  elsif Is_Box (Ref.Referent) or else Num_Comps = 0
                    or else (for some J in 1 .. Num_Comps =>
                               Present (J) = Unknown)
                  then
                     --  Leave "others" as it is, unless it has a box, since
                     --  components that are not mentioned get their defaults
                     if Is_Box (Ref.Referent) then
                        Changed := True;
                        for J in 1 .. Num_Comps loop
                           if not Mentioned (J)
                             and then
                               (not Has_Default (Nth_Component (Sym, J))
                                or else
                                  (Has_Discriminants (Sym)
                                   and then Present (J) = Yes))
                           then
                              Add_Component (J, Ref.Referent);
                           end if;
                        end loop;
                     else
                        Lists.Append (Operands, Opnd);
                     end if;
                  else
                     Changed := True;
                     for J in 1 .. Num_Comps loop
                        if not Mentioned (J) and then Present (J) = Yes then
                           Add_Component (J, Ref.Referent);
                        end if;
                     end loop;
                  end if;
               end;
            end if;
         end;
      end loop;
      if Changed and then Lists.Length (Operands) = 1
        and then Tree_Ptr_Of (Lists.Nth_Element (Operands, 1)).all not in
          Reference.Tree
        and then Nth_Present (1) > 0
      then
         --  (X, others => <>) is not the parenthesized expression (X)
         Operands := Lists.Make ((1 => Reference.Make
           (Key => Identifier.Make
              (Nth_Component (Sym, Nth_Present (1)).Str, Pos),
            Referent => Lists.Nth_Element (Operands, 1))));
      end if;
      if Changed then
         --  The operands might have been visited already
         for I in 1 .. Lists.Length (Operands) loop
            Operands := Lists.Replace_Nth_Element
              (Operands, I,
               Unresolved_Copy (Lists.Nth_Element (Operands, I)));
         end loop;
         Result := Invocation.Make
           (Kind => Invocation.Class_Aggregate,
            Prefix => Null_Optional_Tree,
            Operands => Operands,
            Source_Pos => Pos);
      end if;
   end Expand_Record_Aggregate;

   function Has_Others (Agg : Optional_Tree) return Boolean is
   --  Return True if there is an "others" in Agg or in the aggregates that
   --  are its components
      function Is_Iterated_Others (Item : Optional_Tree) return Boolean is
        (Is_Box (Iterator.Tree (Tree_Ptr_Of (Lists.Nth_Element
           (For_Loop_Construct.Tree (Tree_Ptr_Of (Item).all).Iterators, 1))
              .all).Obj_Value));
   begin
      if not Is_Aggregate (Agg)
        and then
          (Tree_Ptr_Of (Agg).all not in Invocation.Tree
           or else Invocation.Tree (Tree_Ptr_Of (Agg).all).Kind /=
             Invocation.Container_Aggregate)
      then
         return False;
      end if;
      declare
         Items : constant Lists.List :=
           Invocation.Tree (Tree_Ptr_Of (Agg).all).Operands;
      begin
         return (for some I in 1 .. Lists.Length (Items) =>
                   (if Is_Comprehension (Lists.Nth_Element (Items, I))
                    then Is_Iterated_Others (Lists.Nth_Element (Items, I))
                      or else Has_Others (For_Loop_Construct.Tree (Tree_Ptr_Of
                        (Lists.Nth_Element (Items, I)).all).Loop_Body)
                    elsif Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all in
                      Reference.Tree
                    then Is_Box (Reference.Tree (Tree_Ptr_Of
                           (Lists.Nth_Element (Items, I)).all).Key)
                      or else Has_Others (Reference.Tree (Tree_Ptr_Of
                           (Lists.Nth_Element (Items, I)).all).Referent)
                    else Has_Others (Lists.Nth_Element (Items, I))));
      end;
   end Has_Others;

   function With_Object_Bounds
     (Sym : Sym_Ptr; Agg, Object : Optional_Tree; Pos : Position)
      return Optional_Tree is
      Bounds : Lists.List;

      function Object_Bound (Attribute : String; Dimension : Positive)
        return Optional_Tree is
         Img : constant String := Positive'Image (Dimension);
      begin
         return Call
           (Property.Make
              (Operand => Copy_Tree (Object),
               Property_Id => Id ("@" & Attribute, Pos),
               Source_Pos => Pos),
            Lists.Make ((1 => Id (Img (Img'First + 1 .. Img'Last), Pos))),
            Pos);
      end Object_Bound;
   begin
      if not
        (Has_Others (Agg)
         or else
           (Lists.Is_Empty (Invocation.Tree (Tree_Ptr_Of (Agg).all).Operands)
            and then Row_Type (Sym, 2) = Row_Type (Sym, 1)))
               --  The bounds of "" and [] come from the target
        or else Not_Null (Bound (Sym, "First", 1, Sym.Enclosing_Region, Pos))
      then
         return Null_Optional_Tree;
      end if;
      for Dimension in 1 .. Max_Chain loop
         exit when Dimension > 1 and then Row_Type (Sym, Dimension) =
           Row_Type (Sym, Dimension - 1);
         Lists.Append
           (Bounds, Interval
              (Object_Bound ("First", Dimension),
               Object_Bound ("Last", Dimension), Pos));
      end loop;
      return Invocation.Make
        (Kind => Invocation.Class_Aggregate,
         Prefix => Invocation.Make
           (Kind => Invocation.General_Invocation,
            Prefix => Reference_To (Sym, Sym.Enclosing_Region, Pos),
            Operands => Bounds,
            Source_Pos => Pos),
         Operands => Lists.Make ((1 => Agg)),
         Source_Pos => Pos);
   end With_Object_Bounds;

   function Access_Value_Function
     (Name : String; Type_Name : Optional_Tree; Pos : Position)
      return Optional_Tree is
   --  Return A2X.Core.Operation_Values (Type_Name).Name
     (Qualified_Name.Make
        (Prefix => Invocation.Make
           (Kind => Invocation.Module_Instantiation,
            Prefix => Qualified_Name.Make
              (Prefix => Qualified_Name.Make
                 (Prefix => Id ("A2X", Pos), Id => Id ("Core", Pos)),
               Id => Id ("Operation_Values", Pos)),
            Operands => Lists.Make ((1 => Type_Name)),
            Source_Pos => Pos),
         Id => Id ('"' & Name & '"', Pos)));

   function Compare_Operations
     (Left, Right, Type_Name : Optional_Tree; Pos : Position)
      return Optional_Tree is
     (Call
        (Access_Value_Function ("compare", Type_Name, Pos),
         Lists.Make ((Unresolved_Copy (Left), Unresolved_Copy (Right))),
         Pos));

   Not_Null_Name : constant String := """not_null""";

   function Is_Known_Not_Null (Value : Optional_Tree; From : Region_Ptr)
     return Boolean is
   --  Return True if Value, of an access type, cannot be null: X'Access, an
   --  allocator, a value that has been checked, or a variable whose subtype
   --  excludes null
   begin
      if Tree_Ptr_Of (Value).all in Invocation.Tree
        and then Invocation."="
          (Invocation.Tree (Tree_Ptr_Of (Value).all).Kind,
           Invocation.Class_Aggregate)
        and then Is_Null (Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix)
        and then Lists.Length
          (Invocation.Tree (Tree_Ptr_Of (Value).all).Operands) = 1
      then
         --  The value of an expression function
         return Is_Known_Not_Null
           (Lists.Nth_Element
              (Invocation.Tree (Tree_Ptr_Of (Value).all).Operands, 1), From);
      elsif Tree_Ptr_Of (Value).all in Invocation.Tree
        and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix)
      then
         declare
            Func : constant Optional_Tree :=
              Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix;
         begin
            if Tree_Ptr_Of (Func).all in Identifier.Tree
              and then Subtree_Image (Func) in
                """access_to""" | """new_object"""
            then
               return True;
            elsif Tree_Ptr_Of (Func).all in Qualified_Name.Tree
              and then Subtree_Image (Qualified_Name.Tree
                (Tree_Ptr_Of (Func).all).Id) = Not_Null_Name
            then
               return True;
            end if;
         end;
      end if;
      return Excludes_Null (Subtype_Of (Value, From));
   end Is_Known_Not_Null;

   function Is_Absent_Component (Value : Optional_Tree; From : Region_Ptr)
     return Boolean is
   --  Return True for a box, and for the value of a component that might not
   --  exist, in T@Init and T@Constrain; see Initial_Value and
   --  Discriminant_Functions in ada_strict.y
     (if Is_Box (Value) then True
      elsif Is_Null_Literal (Value)
      then From.Associated_Symbol /= null
        and then Ends_With (From.Associated_Symbol, "@Constrain")
      elsif Tree_Ptr_Of (Value).all in Conditional.Tree
      then Not_Null (Conditional.Tree (Tree_Ptr_Of (Value).all).Else_Part)
        and then Is_Absent_Component
          (Conditional.Tree (Tree_Ptr_Of (Value).all).Else_Part, From)
      else Tree_Ptr_Of (Value).all in Invocation.Tree
        and then Invocation."="
          (Invocation.Tree (Tree_Ptr_Of (Value).all).Kind,
           Invocation.Class_Aggregate)
        and then Invocation.Tree (Tree_Ptr_Of (Value).all).Is_Checked
        and then Lists.Length
          (Invocation.Tree (Tree_Ptr_Of (Value).all).Operands) = 1
        and then Is_Null_Literal (Lists.Nth_Element
          (Invocation.Tree (Tree_Ptr_Of (Value).all).Operands, 1)));

   function With_Null_Check
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr)
      return Optional_Tree is
     (if not Excludes_Null (Sym) or else Is_Absent_Component (Value, From)
        or else Is_Known_Not_Null (Value, From)
      then Value
      else Call
        (Access_Value_Function
           ("not_null", Reference_To (Sym, From, Find_Source_Pos (Value)),
            Find_Source_Pos (Value)),
         Lists.Make ((1 => Value)), Find_Source_Pos (Value)));

   function Unresolved_Copy (OT : Optional_Tree) return Optional_Tree is
   --  Return a copy of the expression OT that can be visited again.
   --  Copy_Tree by itself would copy the results of the first visit.
      function Has_Declare_Expr (Node : Optional_Tree) return Boolean is
      --  Return True if Node contains declarations, which have to be copied
      --  as well.  The second pass then does the first pass for them.
        (Not_Null (Node)
         and then
           (Is_Declare_Expr (Node)
            or else (for some I in 1 .. Num_Operands (Tree_Ptr_Of (Node).all)
                       => Has_Declare_Expr
                         (Nth_Operand (Tree_Ptr_Of (Node).all, I)))));

      Result : constant Optional_Tree :=
        (if Has_Declare_Expr (OT) then Instances.Deep_Copy (OT)
         else Copy_Tree (OT));

      procedure Clear (Node : Optional_Tree) is
      begin
         if Is_Null (Node) then
            return;
         end if;
         declare
            T : Trees.Tree'Class renames Tree_Ptr_Of (Node).all;
         begin
            --  Others, such as quantified expressions, have a scope that was
            --  created by the first pass, so leave them as they are
            if T in Identifier.Tree | Invocation.Tree | Binary.Tree
              | Unary.Tree | Property.Tree | Selection.Tree
              | Qualified_Name.Tree | Reference.Tree | Conditional.Tree
            then
               T.Sem_Info := null;
               if T in Invocation.Tree
                 and then Not_Null (Invocation.Tree (T).Expanded_Name)
               then
                  Invocation.Tree (T).Prefix :=
                    Copy_Tree (Invocation.Tree (T).Expanded_Name);
                  Invocation.Tree (T).Expanded_Name := Null_Optional_Tree;
               end if;
               for I in 1 .. Num_Operands (T) loop
                  Clear (Nth_Operand (T, I));
               end loop;
            end if;
         end;
      end Clear;
   begin
      Clear (Result);
      return Result;
   end Unresolved_Copy;

   function Ends_With (Sym : Sym_Ptr; Suffix : String) return Boolean is
     (Ada.Strings.Fixed.Tail (Sym_Name (Sym), Suffix'Length) = Suffix);

   function Predicate_Owners
     (Sym : Sym_Ptr; For_Check : Boolean := False) return Sym_List is
   --  Return the subtypes whose predicates apply to subtype Sym, starting
   --  with Sym itself.  If For_Check is True, return none if the assertion
   --  policy was Ignore for the first of them; if it was Check, then the
   --  others are checked in any case, RM 3.2.4 (7-14).
      Result : Sym_List;
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null
           or else Is_Base_Subtype (Next)
           or else Ends_With (Next, "@Plain");
         if Hidden (Next, "Satisfies") /= null then
            Result.Append (Next);
         end if;
         Next := Record_Parent (Next);
      end loop;
      if For_Check and then not Result.Is_Empty
        and then Hidden (Result.First_Element, "Unchecked") /= null
      then
         Result.Clear;
      end if;
      return Result;
   end Predicate_Owners;

   function Is_In_Predicate (Region : Region_Ptr) return Boolean is
      Next : Region_Ptr := Region;
   begin
      while Next /= null and then Next.Associated_Symbol /= null loop
         if Ends_With (Next.Associated_Symbol, "@Satisfies")
           or else Ends_With (Next.Associated_Symbol, "@Required")
         then
            return True;
         end if;
         Next := Next.Enclosing_Region;
      end loop;
      return False;
   end Is_In_Predicate;

   function Is_In_Invariant (Region : Region_Ptr) return Boolean is
      Next : Region_Ptr := Region;
   begin
      while Next /= null and then Next.Associated_Symbol /= null loop
         declare
            Name : constant String := Sym_Name (Next.Associated_Symbol);
         begin
            if Ada.Strings.Fixed.Index (Name, "@Holds") > 0
              or else Ada.Strings.Fixed.Index (Name, "@Upheld") > 0
              or else Ada.Strings.Fixed.Index (Name, "@Class_Invariant") > 0
              or else Ada.Strings.Fixed.Index (Name, "@Class_Holds") > 0
              or else Ada.Strings.Fixed.Index (Name, "@Default_Condition") > 0
              or else Ada.Strings.Fixed.Index (Name, "@Default_Holds") > 0
            then
               return True;
            end if;
         end;
         Next := Next.Enclosing_Region;
      end loop;
      return False;
   end Is_In_Invariant;

   function Can_Refer_Ahead (Region : Region_Ptr) return Boolean is
      Next : Region_Ptr := Region;
   begin
      while Next /= null and then Next.Associated_Symbol /= null loop
         declare
            Name : constant String := Sym_Name (Next.Associated_Symbol);
         begin
            if Ada.Strings.Fixed.Index (Name, "@Put_Image") > 0
              or else Ada.Strings.Fixed.Index (Name, "@stream_") > 0
              or else Ada.Strings.Fixed.Index (Name, "@class_stream_") > 0
            then
               return True;
            end if;
         end;
         Next := Next.Enclosing_Region;
      end loop;
      return In_Contract or else Is_In_Predicate (Region)
        or else Is_In_Invariant (Region);
   end Can_Refer_Ahead;

   function Has_Predicate
     (Sym : Sym_Ptr; For_Check : Boolean := False) return Boolean is
     (Sym /= null and then not Predicate_Owners (Sym, For_Check).Is_Empty);

   function Predicate_Call
     (Its_Owner, Sym : Sym_Ptr; Suffix : String; Value : Optional_Tree;
      From : Region_Ptr; Pos : Position; Convert_Result : Boolean := False)
      return Optional_Tree is
   --  Return Its_Owner@Suffix (Value), where Value is of subtype Sym, which
   --  inherits the predicates of Its_Owner
      Is_Derived : constant Boolean :=
        Declared_Type (Its_Owner) /= Declared_Type (Sym);
      Result : Optional_Tree :=
        (if not Is_Derived then Value
         else Call
           (Reference_To (Hidden (Its_Owner, "Plain"), From, Pos),
            Lists.Make ((1 => Value)), Pos));
   begin
      Result := Call
        (Reference_To (Hidden (Its_Owner, Suffix), From, Pos),
         Lists.Make ((1 => Result)), Pos);
      return
        (if not Convert_Result or else not Is_Derived then Result
         else Call
           (Reference_To (Declared_Type (Sym), From, Pos),
            Lists.Make ((1 => Result)), Pos));
   end Predicate_Call;

   Checked_Name : constant String := "@Default_Value";

   function With_Test
     (Value, Test : Optional_Tree; Pos : Position;
      Mark : Optional_Tree := Null_Optional_Tree) return Optional_Tree;
   --  Return an expression that declares the constant Checked_Name with this
   --  value, of type Mark if it is not null, and yields it after Test

   function Exclusion_Test (Value : Optional_Tree; Pos : Position)
     return Optional_Tree is
   --  Return a test that raises Constraint_Error if Value is null
     (Core_Call
        ("Exclusion_Check",
         Lists.Make ((1 => Unary.Make
           (Operator => Unary.Is_Null_Op, Operand => Value))), Pos));

   function Is_Anonymous_Exclusion (Mark : Optional_Tree) return Boolean is
   --  Return True for "not null access T"
     (Is_Not_Null (Mark)
      and then Tree_Ptr_Of (Qualifier.Unqualified_Tree (Mark)).all not in
        Identifier.Tree | Selection.Tree);

   function Checked_For_Mark
     (Value, Mark : Optional_Tree; From : Region_Ptr) return Optional_Tree is
     (if Is_Null (Value) or else not Is_Anonymous_Exclusion (Mark)
        or else Is_Absent_Component (Value, From)
        or else Is_Known_Not_Null (Value, From)
      then Value
      elsif Is_Null_Literal (Value)
      then With_Test
        (Value, Exclusion_Test (Value, Find_Source_Pos (Value)),
         Find_Source_Pos (Value))
      else With_Test
        (Value,
         Exclusion_Test
           (Id (Checked_Name, Find_Source_Pos (Value)),
            Find_Source_Pos (Value)),
         Find_Source_Pos (Value),
         Mark =>
           (if Tree_Ptr_Of (Qualifier.Unqualified_Tree (Mark)).all in
              Operation.Tree
            then Null_Optional_Tree
            else Unresolved_Copy (Qualifier.Unqualified_Tree (Mark)))));

   function Checked_For_Object
     (Value, Object : Optional_Tree; From : Region_Ptr) return Optional_Tree
   is
      Prefix_Type : Sym_Ptr;
   begin
      if Tree_Ptr_Of (Object).all in Identifier.Tree then
         return Checked_For_Mark
           (Value, Mark_Of_Object (Name_Symbol (Object, From)), From);
      elsif Tree_Ptr_Of (Object).all in Selection.Tree then
         Prefix_Type := Subtype_Of
           (Selection.Tree (Tree_Ptr_Of (Object).all).Prefix, From);
         return Checked_For_Mark
           (Value,
            Mark_Of_Object
              (if Prefix_Type = null then Name_Symbol (Object, From)
               else Component
                 (Prefix_Type,
                  Selection.Tree (Tree_Ptr_Of (Object).all).Selector)),
            From);
      end if;
      return Value;
   end Checked_For_Object;

   function Satisfies_Predicates
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr;
      Pos : Position; Is_Check : Boolean := False) return Optional_Tree is
      Result, Test : Optional_Tree;
   begin
      if Sym = null then
         return Null_Optional_Tree;
      end if;
      for S of reverse Predicate_Owners (Sym, For_Check => Is_Check) loop
         Test := Predicate_Call
           (S, Sym, (if Is_Check then "Required" else "Satisfies"),
            Copy_Tree (Value), From, Pos);
         Result :=
           (if Is_Null (Result) then Test
            else Binary.Make
              (Binary.And_Then_Op, Result, Test, Source_Pos => Pos));
      end loop;
      return Result;
   end Satisfies_Predicates;

   function Enforced
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr)
      return Optional_Tree is
      Owners : constant Sym_List := Predicate_Owners (Sym, For_Check => True);
      Pos : constant Position := Find_Source_Pos (Value);
      Result : Optional_Tree := Value;
   begin
      if Is_Tagged (Sym)
        and then (for some S of Owners =>
                    Declared_Type (S) /= Declared_Type (Sym))
      then
         --  A conversion to the parent type and back would lose components
         if Is_Aggregate (Value)
           and then Is_Null (Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix)
         then
            Result := Qualified (Reference_To (Sym, From, Pos), Value, Pos);
            Invocation.Tree (Tree_Ptr_Of (Result).all).Is_Checked := True;
         end if;
         return With_Test
           (Result,
            Satisfies_Predicates
              (Id (Checked_Name, Pos), Sym, From, Pos, Is_Check => True), Pos);
      end if;
      for S of reverse Owners loop
         Result := Predicate_Call
           (S, Sym, "Enforced", Result, From, Find_Source_Pos (Value),
            Convert_Result => True);
      end loop;
      return Result;
   end Enforced;

   function Has_Default_Part (Sym : Sym_Ptr) return Boolean is
   --  Return True if some part of an object of type Sym that is not
   --  initialized explicitly gets a value that the program specifies
      Init : Sym_Ptr;

      function Is_Specified (Value : Optional_Tree; From : Region_Ptr)
        return Boolean is
      --  Value is an item of the aggregate of T@Init; see Default_Function
      --  in ada_strict.y
      begin
         if Is_Null (Value) then
            return False;
         elsif Tree_Ptr_Of (Value).all in Reference.Tree then
            declare
               Item : Reference.Tree renames
                 Reference.Tree (Tree_Ptr_Of (Value).all);
            begin
               if Not_Null (Item.Key)
                 and then Subtree_Image (Item.Key) = "@Extend"
                 and then Tree_Ptr_Of (Item.Referent).all not in Property.Tree
               then
                  return Has_Default_Part (Type_Symbol (Item.Referent, From));
               end if;
               return Is_Specified (Item.Referent, From);
            end;
         elsif Tree_Ptr_Of (Value).all in Property.Tree
           and then Subtree_Image (Property.Tree
             (Tree_Ptr_Of (Value).all).Property_Id) = "@Default"
         then
            declare
               Its_Type : Optional_Tree :=
                 Property.Tree (Tree_Ptr_Of (Value).all).Operand;
            begin
               if Tree_Ptr_Of (Its_Type).all in Invocation.Tree then
                  Its_Type := Invocation.Tree
                    (Tree_Ptr_Of (Its_Type).all).Prefix;
               end if;
               return Has_Default_Part (Type_Symbol (Its_Type, From));
            end;
         elsif Tree_Ptr_Of (Value).all in Conditional.Tree then
            --  A component of a variant
            return Is_Specified
              (Conditional.Tree (Tree_Ptr_Of (Value).all).Then_Part, From);
         elsif Tree_Ptr_Of (Value).all in Identifier.Tree then
            --  A discriminant is not a default; see Has_Default_Discriminants
            declare
               Sym : constant Sym_Ptr := Lookup_In_Region
                 (From, Identifier.Tree (Tree_Ptr_Of (Value).all).Str);
            begin
               return Sym = null
                 or else Is_Null (Sym.Definition)
                 or else Tree_Ptr_Of (Sym.Definition).all not in
                   Param_Decl.Tree;
            end;
         else
            return True;
         end if;
      end Is_Specified;
   begin
      if Sym = null then
         return False;
      elsif Find (Sym, "Initial") /= null
        or else Find (Sym, "Initial_Comp") /= null
        or else Has_Default_Discriminants (Sym)
      then
         return True;
      elsif Is_Array (Sym) then
         return Has_Default_Part (Find (Sym, "Comp"));
      end if;
      Init := Find (Sym, "Init");
      if Init = null or else Is_Null (Init.Definition)
        or else Tree_Ptr_Of (Init.Definition).all not in Operation.Tree
      then
         return False;
      end if;
      declare
         Value : constant Optional_Tree := Operation.Tree
           (Tree_Ptr_Of (Init.Definition).all).Statements;
         From : constant Region_Ptr :=
           (if Init.Nested_Region = null then Init.Enclosing_Region
            else Init.Nested_Region);
      begin
         return Not_Null (Value)
           and then
             (Tree_Ptr_Of (Value).all not in Invocation.Tree
              or else
                (for some I in 1 .. Lists.Length
                   (Invocation.Tree (Tree_Ptr_Of (Value).all).Operands) =>
                 Is_Specified
                   (Lists.Nth_Element (Invocation.Tree
                      (Tree_Ptr_Of (Value).all).Operands, I), From)));
      end;
   end Has_Default_Part;

   function Default_Object
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr)
      return Optional_Tree is
     (if Is_Null (Value) or else not Has_Predicate (Sym, For_Check => True)
        or else not Has_Default_Part (Sym)
      then Value
      else Enforced (Value, Sym, From));

   function Constraint_Checked
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr)
      return Optional_Tree is
      Pos : Position;
      Low, High : Optional_Tree;

      function Is_Check return Boolean is
      --  Return True if Value is already the result of Checked
         T : Trees.Tree'Class renames Tree_Ptr_Of (Value).all;
      begin
         if T not in Invocation.Tree
           or else Is_Null (Invocation.Tree (T).Prefix)
         then
            return False;
         end if;
         declare
            Func : Trees.Tree'Class renames
              Tree_Ptr_Of (Invocation.Tree (T).Prefix).all;
         begin
            return Func in Qualified_Name.Tree
              and then Tree_Ptr_Of (Qualified_Name.Tree (Func).Id).all in
                Identifier.Tree
              and then Strings.To_String
                (Identifier.Tree
                   (Tree_Ptr_Of (Qualified_Name.Tree (Func).Id).all).Str) =
                """check_range""";
         end;
      end Is_Check;

      function With_Discriminant_Check (Value : Optional_Tree)
        return Optional_Tree is
        (if not Has_Discriminants (Sym) or else not Is_Constrained (Sym)
         then Value
         else Discriminant_Call
           (Sym, "Checked",
            Lists.Make
              ((Constraint_Object (Sym, From, Find_Source_Pos (Value)),
                Value)),
            From, Find_Source_Pos (Value),
            Convert_Operands => True, Convert_Result => True));

      function Is_Default return Boolean is
      --  Return True if Value is T'@Default, which is not initialized
        (Tree_Ptr_Of (Value).all in Property.Tree
         and then Strings.To_String
           (Identifier.Tree
              (Tree_Ptr_Of
                 (Property.Tree
                    (Tree_Ptr_Of (Value).all).Property_Id).all).Str) =
             "@Default");

      function Is_No_Value (Value : Optional_Tree) return Boolean is
      --  Return True for null or T::(null)
        (Not_Null (Value)
         and then
           (if Tree_Ptr_Of (Value).all in Identifier.Tree
            then Sym_Name (Identifier.Tree (Tree_Ptr_Of (Value).all)) = "null"
            elsif Is_Box (Value) then True
            else Tree_Ptr_Of (Value).all in Invocation.Tree
              and then Invocation."="
                (Invocation.Tree (Tree_Ptr_Of (Value).all).Kind,
                 Invocation.Class_Aggregate)
              and then Lists.Length (Invocation.Tree
                (Tree_Ptr_Of (Value).all).Operands) = 1
              and then Is_No_Value (Lists.Nth_Element
                (Invocation.Tree (Tree_Ptr_Of (Value).all).Operands, 1))));

      function Checked_Object (Value : Optional_Tree) return Optional_Tree is
      --  Do the work of Checked if Sym is not an access subtype
      begin
      Pos := Find_Source_Pos (Value);
      if Is_No_Value (Value) then
         --  This is a component without an initial value
         return Value;
      elsif Tree_Ptr_Of (Value).all in Conditional.Tree
        and then Is_No_Value
          (Conditional.Tree (Tree_Ptr_Of (Value).all).Else_Part)
      then
         --  A component of a variant
         declare
            Result : constant Optional_Tree := Unresolved_Copy (Value);
            Choice : Conditional.Tree renames
              Conditional.Tree (Tree_Ptr_Of (Result).all);
            Checked_Part : constant Optional_Tree :=
              Constraint_Checked (Choice.Then_Part, Sym, From);
         begin
            if Checked_Part = Choice.Then_Part then
               --  There is nothing to check.  Value might have been visited,
               --  and the copy would not be.
               return Value;
            end if;
            Choice.Then_Part := Checked_Part;
            return Result;
         end;
      elsif Is_Aggregate (Value) then
         declare
            --  If Value has been visited, checks added to it would never be
            --  visited, so add them to a copy
            Result : constant Optional_Tree := Unresolved_Copy (Value);
         begin
            Check_Components
              (Invocation.Tree (Tree_Ptr_Of (Result).all), Sym, From);
            return With_Discriminant_Check
              (if Has_Discriminants (Sym)
                 and then Crosses_New_Type (Sym, "Checked")
               then Qualified
                 (Reference_To (Declared_Type (Sym), From, Pos), Result, Pos)
               else Result);
         end;
      end if;
      Pos := Find_Source_Pos (Value);
      if Has_Discriminants (Sym) then
         return
           (if Subtype_Of (Value, From) = Sym then Value
            else With_Discriminant_Check (Value));
      end if;
      Get_Bounds (Sym, From, Pos, Low, High);
      if Is_Null (Low) or else Subtype_Of (Value, From) = Sym then
         --  No constraint, or a variable of the same subtype
         return Value;
      end if;
      return Call
        (Member (Sym, """check_range""", From, Pos),
         Lists.Make ((Value, Low, High)), Pos);
      end Checked_Object;
   begin
      if Is_Null (Value) or else Sym = null or else Is_Array (Sym)
        or else Is_Check or else Is_Default
        or else Always_In_Range (Value, Sym)
      then
         return Value;
      end if;
      if From.Associated_Symbol /= null
        and then Ada.Strings.Fixed.Tail
          (Sym_Name (From.Associated_Symbol), 15) = "@Checked_Access"
      then
         --  This is the result of the function that does the check
         return Value;
      end if;
      if Find (Sym, "Checked_Access") /= null then
         --  An access subtype with a constraint
         return
           (if Subtype_Of (Value, From) = Sym
              or else
                (Tree_Ptr_Of (Value).all in Identifier.Tree
                 and then Strings.To_String (Identifier.Tree
                   (Tree_Ptr_Of (Value).all).Str) = "null")
            then Value
            elsif Designated_Type (Sym) = null then Checked_Object (Value)
            else Discriminant_Call
              (Sym, "Checked_Access", Lists.Make ((1 => Value)), From,
               Find_Source_Pos (Value),
               Convert_Operands => True, Convert_Result => True));
      end if;
      return With_Null_Check (Checked_Object (Value), Sym, From);
   end Constraint_Checked;

   function Checked
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr)
      return Optional_Tree is
      Result : constant Optional_Tree :=
        Constraint_Checked (Value, Sym, From);
      Region_Name : constant String :=
        (if From.Associated_Symbol = null then ""
         else Sym_Name (From.Associated_Symbol));
      Owners : Sym_List;

      function Is_Exempt (Value : Optional_Tree) return Boolean is
      --  Return True for a component that has no initial value, for an object
      --  that only has the discriminants of a constraint, and for the result
      --  of a function that already did the check
         T : Trees.Tree'Class renames Tree_Ptr_Of (Value).all;
      begin
         if T in Identifier.Tree then
            return Sym_Name (Identifier.Tree (T)) = "null"
              and then
                (Designated_Type (Sym) = null
                 or else Ada.Strings.Fixed.Index (Region_Name, "@") > 0);
         elsif Is_Box (Value) then
            return True;
         elsif T in Property.Tree then
            return Subtree_Image (Property.Tree (T).Property_Id) in
              "@Default" | "@Constraint";
         elsif T in Conditional.Tree then
            --  A component of a variant
            return Not_Null (Conditional.Tree (T).Else_Part)
              and then Is_Exempt (Conditional.Tree (T).Else_Part);
         elsif T in Invocation.Tree then
            return
              (Invocation."="
                 (Invocation.Tree (T).Kind, Invocation.Class_Aggregate)
               and then Lists.Length (Invocation.Tree (T).Operands) = 1
               and then Not_Null
                 (Lists.Nth_Element (Invocation.Tree (T).Operands, 1))
               and then Tree_Ptr_Of (Lists.Nth_Element
                 (Invocation.Tree (T).Operands, 1)).all in Identifier.Tree
               and then Is_Exempt
                 (Lists.Nth_Element (Invocation.Tree (T).Operands, 1)))
              or else
                (Not_Null (Invocation.Tree (T).Prefix)
                 and then Ada.Strings.Fixed.Index
                   (Subtree_Image (Invocation.Tree (T).Prefix),
                    "@Enforced") > 0);
         else
            return False;
         end if;
      end Is_Exempt;
   begin
      if Is_Null (Value) or else Sym = null then
         return Result;
      end if;
      Owners := Predicate_Owners (Sym, For_Check => True);
      if Owners.Is_Empty or else Is_Exempt (Value)
        or else Ada.Strings.Fixed.Index
          (Region_Name, Sym_Name (Sym) & "@") = 1
        --  One of the hidden functions of the type, such as T@Init
        or else Ada.Strings.Fixed.Tail (Region_Name, 15) = "@Checked_Access"
        or else
          (Is_Scalar (Sym)
           and then (for all S of Owners =>
                       Hidden (S, "Static_Predicate") /= null)
           and then Subtype_Of (Value, From) = Sym)
      then
         return Result;
      end if;
      return Enforced (Result, Sym, From);
   end Checked;

   function Param_Excludes_Null
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
   --  Return True if the parameter Name is of an anonymous access type that
   --  excludes null
     (Is_Anonymous_Exclusion (Mark_Of_Object (Name_Symbol (Name, From))));

   function Constraint_Param_Check
     (Name : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
   --  Do the work of Param_Check for the constraint
      Sym : constant Sym_Ptr := Subtype_Of (Name, From);
      Low, High : Optional_Tree;
   begin
      if Sym /= null and then Designated_Type (Sym) /= null
        and then not Excludes_Null (Sym)
      then
         return Require (Access_Fits (Sym, Name, From, Pos), From, Pos);
      elsif Excludes_Null (Sym) or else Param_Excludes_Null (Name, From) then
         Low := Exclusion_Test (Copy_Tree (Name), Pos);
         return
           (if Sym = null or else Designated_Type (Sym) = null then Low
            else Binary.Make
              (Binary.And_Then_Op, Low,
               Require (Access_Fits (Sym, Name, From, Pos), From, Pos),
               Source_Pos => Pos));
      elsif Sym /= null and then Is_Array (Sym) then
         Low := Bound (Sym, "First", 1, From, Pos);
         High := Bound (Sym, "Last", 1, From, Pos);
         if Not_Null (Low) and then Not_Null (High) then
            return Call
              (Member (Sym, """check_length""", From, Pos),
               Lists.Make ((Name, Low, High)), Pos);
         end if;
      elsif Has_Discriminants (Sym) then
         if Is_Constrained (Sym) then
            return Require
              (Discriminant_Call
                 (Sym, "Matches",
                  Lists.Make ((Constraint_Object (Sym, From, Pos), Name)),
                  From, Pos, Convert_Operands => True), From, Pos);
         end if;
      elsif Sym /= null then
         Get_Bounds (Sym, From, Pos, Low, High);
         if Not_Null (Low) then
            return Binary.Make
              (Binary.Equal_Op,
               Call
                 (Member (Sym, """check_range""", From, Pos),
                  Lists.Make ((Name, Low, High)), Pos),
               Copy_Tree (Name), Source_Pos => Pos, Is_Predefined => True);
            --  A user-defined "=" might have the same parameters
         end if;
      end if;
      return Standard_True (Pos);
   end Constraint_Param_Check;

   function Param_Check
     (Name : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
      Predicates : constant Optional_Tree := Satisfies_Predicates
        (Name, Subtype_Of (Name, From), From, Pos, Is_Check => True);
      Constraint : constant Optional_Tree :=
        Constraint_Param_Check (Name, From, Pos);
   begin
      return
        (if Is_Null (Predicates) then Constraint
         else Binary.Make
           (Binary.And_Then_Op, Constraint, Predicates, Source_Pos => Pos));
   end Param_Check;

   function Needs_Param_Check
     (Name : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Boolean is
     (Subtree_Image (Param_Check (Name, From, Pos)) /=
        Subtree_Image (Standard_True (Pos)));

   ----------------
   -- Invariants --
   ----------------

   function Package_Tree (Region : Region_Ptr) return Optional_Tree is
   --  Return the declaration of the package with the given region, or null
      Def : constant Optional_Tree :=
        (if Region = null or else Region.Associated_Symbol = null
         then Null_Optional_Tree else Region.Associated_Symbol.Definition);
   begin
      if Is_Null (Def) then
         return Null_Optional_Tree;
      elsif Tree_Ptr_Of (Def).all in Module.Tree then
         return Def;
      elsif Tree_Ptr_Of (Def).all in Block_Stmt.Tree then
         return Block_Stmt.Tree (Tree_Ptr_Of (Def).all).Package_Tree;
      else
         return Null_Optional_Tree;
      end if;
   end Package_Tree;

   function Is_Boundary (Its_Type : Sym_Ptr; Region : Region_Ptr)
     return Boolean is
   --  Return True if what is declared in the visible part of the package with
   --  this region is in the immediate scope of Its_Type and also visible
   --  outside of this scope, RM 7.3.2 (8.3/5, 8.4/5)
      Next : Region_Ptr := Region;
      Unit : Optional_Tree;

      function Is_Same (Left, Right : Region_Ptr) return Boolean is
        (Left = Right
         or else (Left.Syms /= null and then Left.Syms = Right.Syms));

      function Is_Within (Inner : Region_Ptr) return Boolean is
      --  Return True if Inner is within the region of Its_Type
         Outer : Region_Ptr := Inner;
      begin
         for I in 1 .. Max_Chain loop
            exit when Outer = null;
            if Is_Same (Outer, Its_Type.Enclosing_Region) then
               return True;
            end if;
            Outer := Outer.Enclosing_Region;
         end loop;
         return False;
      end Is_Within;

      function Is_In_Package_Body (Inner : Region_Ptr) return Boolean is
      --  Return True if Inner is the region of a package, which is not a
      --  library unit, that is declared directly in the package of Its_Type.
      --  As it is in neither part of the spec, it is in the body.
        (Inner.Enclosing_Region /= null
         and then Is_Same (Inner.Enclosing_Region, Its_Type.Enclosing_Region)
         and then Tree_Ptr_Of (Module.Tree
           (Tree_Ptr_Of (Package_Tree (Inner)).all).Name).all
             in Identifier.Tree);
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null;
         if Is_Same (Next, Its_Type.Enclosing_Region) then
            return True;
         end if;
         Unit := Package_Tree (Next);
         if Not_Null (Unit) and then Next.Lookup_Parent /= null
           and then Module.Tree (Tree_Ptr_Of (Unit).all).Generic_Place =
             Visible_Part
           and then not Is_Within (Next.Enclosing_Region)
         then
            --  An instance outside the package of the type, where the generic
            --  unit might be declared
            return Is_Boundary (Its_Type, Next.Lookup_Parent);
         end if;
         exit when Is_Null (Unit)
           or else Tree_Ptr_Of (Unit).Place = Private_Part
           or else
             (Tree_Ptr_Of (Unit).Place = Elsewhere
              and then Is_In_Package_Body (Next))
           or else Module.Tree (Tree_Ptr_Of (Unit).all).Is_Private_Child;
         Next := Next.Enclosing_Region;
      end loop;
      return False;
   end Is_Boundary;

   function Hash_Sym (Sym : Sym_Ptr) return Ada.Containers.Hash_Type is
     (Ada.Strings.Hash (Sym_Name (Sym)));

   package Sym_Flags is new Ada.Containers.Hashed_Maps
     (Key_Type => Sym_Ptr, Element_Type => Boolean, Hash => Hash_Sym,
      Equivalent_Keys => "=");
   Known_Parts : Sym_Flags.Map;
   --  For a type, whether it has a part with an invariant
   Known_Defaults : Sym_Flags.Map;
   --  For a type, whether something is checked after an object is initialized
   --  by default

   function Has_Invariant (Sym : Sym_Ptr) return Boolean is
   --  Return True if an invariant that is checked applies to type Sym itself
     (Hidden (Sym, "Upheld") /= null
      and then Hidden (Sym, "Invariant_Unchecked") = null);

   function Is_Abstract_Type (Sym : Sym_Ptr) return Boolean is
      Unit : constant Optional_Tree := Module_Of (Sym);
   begin
      return Not_Null (Unit)
        and then Module.Tree (Tree_Ptr_Of (Unit).all).Is_Abstract;
   end Is_Abstract_Type;

   function Class_Invariant_Owners
     (Sym : Sym_Ptr; Only_Checked : Boolean := True) return Sym_List is
   --  Return the types whose Type_Invariant'Class applies to Sym and is
   --  checked, RM 7.3.2 (8/5): Sym itself, its ancestors and progenitors
      Result : Sym_List;

      procedure Add (Its_Type : Sym_Ptr; Depth : Natural) is
         Unit : Optional_Tree;
      begin
         if Its_Type = null or else Its_Type.Enclosing_Region = null
           or else Depth > Max_Chain
         then
            return;
         end if;
         if Hidden (Its_Type, "Class_Invariant") /= null
           and then
             (not Only_Checked
              or else Hidden (Its_Type, "Class_Invariant_Unchecked") = null)
           and then not Result.Contains (Its_Type)
         then
            Result.Append (Its_Type);
         end if;
         Add (Declared_Type (Record_Parent (Its_Type)), Depth + 1);
         Unit := Module_Of (Its_Type);
         if Not_Null (Unit) then
            declare
               Progenitors : constant Lists.List := Module.Tree
                 (Tree_Ptr_Of (Unit).all).Implements_Interfaces;
               Item : Optional_Tree;
            begin
               for I in 1 .. Lists.Length (Progenitors) loop
                  Item := Lists.Nth_Element (Progenitors, I);
                  Add
                    (Declared_Type (Type_Symbol
                       ((if Tree_Ptr_Of (Item).all in Param_Decl.Tree
                         then Param_Type (Item) else Item),
                        Its_Type.Enclosing_Region)), Depth + 1);
               end loop;
            end;
         end if;
      end Add;
   begin
      if PSC.Ada_Aspects.Has_Invariants and then Sym /= null
        and then Is_Tagged (Sym) and then not Is_Abstract_Type (Sym)
      then
         Add (Sym, 0);
      end if;
      return Result;
   end Class_Invariant_Owners;

   function Condition_Owners
     (Sym : Sym_Ptr; Conversion : Boolean; Only_Checked : Boolean := True)
      return Sym_List is
   --  Return the types whose Default_Initial_Condition applies to Sym and is
   --  checked, RM 7.3.3 (6/5): Sym itself and its ancestors.  If Conversion
   --  is True, only those for which an object of type Sym is converted to
   --  the ancestor, else those that need an instance for Sym.
   --  The former are the untagged ancestors: an operation of the ancestor is
   --  called even if Sym overrides it, RM 7.3.3 (9.a/5).
      Result : Sym_List;
      Next : Sym_Ptr := Sym;
   begin
      if not PSC.Ada_Aspects.Has_Default_Conditions or else Sym = null
        or else Is_Abstract_Type (Sym)
      then
         return Result;
      end if;
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Hidden (Next, "Default_Condition") /= null
           and then
             (not Only_Checked
              or else Hidden (Next, "Default_Condition_Unchecked") = null)
           and then Conversion =
             (Next /= Sym and then Hidden (Next, "Partial_View") = null)
         then
            Result.Append (Next);
         end if;
         Next := Declared_Type (Record_Parent (Next));
      end loop;
      return Result;
   end Condition_Owners;

   function Formal_Owners (Sym : Sym_Ptr) return Sym_List is
   --  Return the formal types whose Default_Initial_Condition applies to Sym
   --  and is checked, RM 7.3.3 (10/5).  In an instance they are subtypes of
   --  the actual type.
      Result : Sym_List;
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Hidden (Next, "Default_Condition_Upheld") /= null then
            Result.Append (Next);
         end if;
         Next := Record_Parent (Next);
      end loop;
      return Result;
   end Formal_Owners;

   function Numbered (Name : String; I : Positive) return String is
     (Name & "_" & Ada.Strings.Fixed.Trim (I'Image, Ada.Strings.Left));

   function Class_Holds (I : Positive) return String is
     (Numbered ("Class_Holds", I));

   function Default_Holds (I : Positive) return String is
     (Numbered ("Default_Holds", I));

   function Num_Instances (Sym : Sym_Ptr; Name : String) return Natural is
   --  Return the number of instances called Name that Invariant_Instances
   --  has made
   begin
      return Result : Natural := 0 do
         while Hidden (Sym, Numbered (Name, Result + 1)) /= null loop
            Result := Result + 1;
         end loop;
      end return;
   end Num_Instances;

   function Class_Invariants (Sym : Sym_Ptr) return Natural is
     (Num_Instances (Sym, "Class_Holds"));

   function Default_Conditions (Sym : Sym_Ptr) return Natural is
     (Num_Instances (Sym, "Default_Holds"));

   type Late_Error is record
      Tree : Optional_Tree;
      Text : Strings.U_String;
      Is_Place : Boolean := False;  --  Tree just gives the position
   end record;

   package Error_Vectors is new Ada.Containers.Vectors (Positive, Late_Error);
   Late_Errors : Error_Vectors.Vector;
   --  Found in the first pass.  Errors reported in the first pass would keep
   --  the second one from finding others.

   procedure Check_Default_Condition (Sym : Sym_Ptr) is
   --  Report the aspect Default_Initial_Condition of Sym if the partial view
   --  has inherited unknown discriminants, RM 7.3.3 (5/5)
      Place : constant Sym_Ptr := Hidden (Sym, "Default_Condition_Place");
      Next : Sym_Ptr := Sym;
   begin
      if Place = null then
         return;
      end if;
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null
           or else Has_Discriminants (Next);
         if Hidden (Next, "Unknown_Discriminants") /= null then
            Late_Errors.Append
              ((Obj_Decl.Tree
                  (Tree_Ptr_Of (Place.Definition).all).Obj_Value,
                Strings.String_Lookup
                  ("Default_Initial_Condition cannot be specified for a type "
                   & "that inherits unknown discriminants"),
                Is_Place => True));
            return;
         end if;
         Next := Declared_Type (Record_Parent (Next));
      end loop;
   end Check_Default_Condition;

   procedure Check_Component_Names (Sym : Sym_Ptr; Unit_Name : String) is
   --  Report the components of the full type in a condition of the private
   --  type Sym: the names in an aspect of the partial view are resolved at
   --  the end of the visible part, RM 13.1.1 (11/3).
   --  Unit_Name is Default_Condition or Class_Invariant.
      Unit : constant Sym_Ptr := Hidden (Sym, Unit_Name);

      function Has_Component (Name : String) return Boolean is
      --  Return True if the full type declares the component itself.
      --  The symbols of an extension's components are not all there yet.
         Next : Sym_Ptr := Lookup_In_Region (Sym.Enclosing_Region, Sym.Str);
      begin
         while Next /= null loop
            if Next.Kind = Module_Sym_Kind and then Not_Null (Next.Definition)
              and then Tree_Ptr_Of (Next.Definition).all in Module.Tree
            then
               declare
                  Decls : Lists.List renames Module.Tree
                    (Tree_Ptr_Of (Next.Definition).all).Module_Exports;
               begin
                  if (for some I in 1 .. Lists.Length (Decls) =>
                        Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all
                          in Obj_Decl.Tree
                        and then To_Lower (Subtree_Image (Obj_Decl.Tree
                          (Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all)
                             .Name)) = To_Lower (Name))
                  then
                     return True;
                  end if;
               end;
            end if;
            Next := Next_Homonym_In_Region (Next);
         end loop;
         return False;
      end Has_Component;

      function Is_Discriminant (Name : String) return Boolean is
         Constrain : constant Sym_Ptr := Find (Sym, "Constrain");
      begin
         if Constrain = null or else Is_Null (Constrain.Definition)
           or else Tree_Ptr_Of (Constrain.Definition).all
             not in Operation.Tree
         then
            return False;
         end if;
         declare
            Params : Lists.List renames Operation.Tree
              (Tree_Ptr_Of (Constrain.Definition).all).Operation_Inputs;
         begin
            return
              (for some I in 1 .. Lists.Length (Params) =>
                 Tree_Ptr_Of (Lists.Nth_Element (Params, I)).all
                   in Param_Decl.Tree
                 and then To_Lower (Subtree_Image (Param_Decl.Tree
                   (Tree_Ptr_Of (Lists.Nth_Element (Params, I)).all).Name)) =
                     To_Lower (Name));
         end;
      end Is_Discriminant;

      procedure Check (OT : Optional_Tree) is
      begin
         if Is_Null (OT) then
            return;
         elsif Tree_Ptr_Of (OT).all in Selection.Tree
           and then Subtree_Image
             (Selection.Tree (Tree_Ptr_Of (OT).all).Prefix) = "@V"
         then
            declare
               Selector : constant Optional_Tree :=
                 Selection.Tree (Tree_Ptr_Of (OT).all).Selector;
               Name : constant String := Subtree_Image (Selector);
            begin
               if Has_Component (Name) and then not Is_Discriminant (Name)
               then
                  Late_Errors.Append
                    ((Selector, Strings.String_Lookup
                       (Name & " is a component of the full type "
                        & Sym_Name (Sym) & ", which is not visible here"),
                      Is_Place => True));
               end if;
            end;
            return;
         end if;
         for I in 1 .. Num_Operands (Tree_Ptr_Of (OT).all) loop
            Check (Nth_Operand (Tree_Ptr_Of (OT).all, I));
         end loop;
      end Check;
   begin
      if Unit = null
        or else (Unit_Name = "Class_Invariant"
                 and then Hidden (Sym, "Partial_View") = null)
        --  The second one is for interfaces
      then
         return;
      end if;
      if Not_Null (Unit.Definition)
        and then Tree_Ptr_Of (Unit.Definition).all in Module.Tree
      then
         declare
            Decls : constant Lists.List := Instances.Exports
              (Instances.Template_Index (Module.Tree
                (Tree_Ptr_Of (Unit.Definition).all).Template));
         begin
            --  The first one is Holds
            if not Lists.Is_Empty (Decls)
              and then Tree_Ptr_Of (Lists.Nth_Element (Decls, 1)).all
                in Operation.Tree
            then
               Check (Operation.Tree (Tree_Ptr_Of
                 (Lists.Nth_Element (Decls, 1)).all).Statements);
            end if;
         end;
      end if;
   end Check_Component_Names;

   function Invariant_Instances
     (Decls : Lists.List; From : Region_Ptr) return Lists.List
   is
      Result : Lists.List;

      procedure Add_For (Sym : Sym_Ptr; Pos : Position) is
         procedure Add
           (Name, Generic_Name : String; Owner : Sym_Ptr) is
            Unit : constant Optional_Tree := Module.Make
              (Name => Id (Sym_Name (Sym) & "@" & Name, Pos),
               Add_On_Label => Lists.Empty_List,
               Is_Interface => True,
               Is_Abstract => False,
               Is_Private => False,
               Is_Concurrent => False,
               Is_Limited => True,
               Has_Formals => False,
               Module_Formals => Lists.Empty_List,
               Extends_Interface => Null_Optional_Tree,
               Implements_Interfaces => Lists.Empty_List,
               Class_Locals => Lists.Empty_List,
               Module_Exports => Lists.Empty_List,
               Module_New_Exports => Lists.Empty_List,
               Module_Implements => Lists.Empty_List);
         begin
            Module.Tree (Tree_Ptr_Of (Unit).all).Instance_Of :=
              Invocation.Make
                (Kind => Invocation.Operation_Call,
                 Prefix => Reference_To
                   (Hidden (Owner, Generic_Name), From, Pos),
                 Operands => Lists.Make ((1 => Id (Sym_Name (Sym), Pos))),
                 Source_Pos => Pos);
            Lists.Append (Result, Unit);
         end Add;

         Owners : Sym_List := Class_Invariant_Owners (Sym);
      begin
         for I in 1 .. Owners.Last_Index loop
            Add (Class_Holds (I), "Class_Invariant", Owners (I));
         end loop;
         Owners := Condition_Owners (Sym, Conversion => False);
         for I in 1 .. Owners.Last_Index loop
            Add (Default_Holds (I), "Default_Condition", Owners (I));
         end loop;
         Check_Default_Condition (Sym);
         Check_Component_Names (Sym, "Class_Invariant");
         Check_Component_Names (Sym, "Default_Condition");
      end Add_For;

      function Is_New (Sym : Sym_Ptr) return Boolean is
      --  Return True if the instances for Sym have not been made
        (Class_Invariants (Sym) = 0 and then Default_Conditions (Sym) = 0
         and then
           (for all J in 1 .. Lists.Length (Result) =>
              Subtree_Image (Module.Tree (Tree_Ptr_Of
                (Lists.Nth_Element (Result, J)).all).Name) not in
                  Sym_Name (Sym) & "@" & Class_Holds (1)
                  | Sym_Name (Sym) & "@" & Default_Holds (1)));
   begin
      if not PSC.Ada_Aspects.Has_Conditions then
         return Result;
      end if;
      for I in 1 .. Lists.Length (Decls) loop
         declare
            Decl : constant Optional_Tree := Lists.Nth_Element (Decls, I);
            Name : Optional_Tree;
            Sym : Sym_Ptr;
         begin
            if Not_Null (Decl) and then Tree_Ptr_Of (Decl).all in Type_Decl.Tree
            then
               Name := Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Name;
               Sym := Type_Symbol (Name, From);
               if Sym /= null and then Declared_Type (Sym) = Sym
                 and then Ada.Strings.Fixed.Index (Sym_Name (Sym), "@") = 0
                 --  Not the formal type of A@Class_Invariant
                 and then Is_New (Sym)
               then
                  Add_For (Sym, Find_Source_Pos (Name));
               end if;
            end if;
         end;
      end loop;
      return Result;
   end Invariant_Instances;

   function Invariant_Test
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr;
      Pos : Position;
      Applies : access function (Its_Type : Sym_Ptr) return Boolean := null;
      Default_Only : Boolean := False; Level : Natural := 0)
      return Optional_Tree is
      Its_Type : constant Sym_Ptr := Declared_Type (Sym);
      Result : Optional_Tree;
      Known : Sym_Flags.Cursor;

      procedure Add (Test : Optional_Tree);
      --  Add Test to Result

      procedure Add_Instances (Name : String; Number : Natural) is
      --  Add the tests of the instances called Name
      begin
         for I in 1 .. Number loop
            Add (Call
              (Selection.Make
                 (Prefix => Reference_To
                    (Hidden (Its_Type, Numbered (Name, I)), From, Pos),
                  Selector => Id ("Upheld", Pos)),
               Lists.Make ((1 => Unresolved_Copy (Value))), Pos));
         end loop;
      end Add_Instances;

      procedure Add_Default_Conditions is
         Owners : constant Sym_List :=
           Condition_Owners (Its_Type, Conversion => True);
      begin
         Add_Instances ("Default_Holds", Default_Conditions (Its_Type));
         for Owner of Owners loop
            Add (Call
              (Selection.Make
                 (Prefix => Reference_To
                    (Hidden (Owner, Default_Holds (1)), From, Pos),
                  Selector => Id ("Upheld", Pos)),
               Lists.Make
                 ((1 => Call
                     (Reference_To (Owner, From, Pos),
                      Lists.Make ((1 => Unresolved_Copy (Value))), Pos))),
               Pos));
         end loop;
      end Add_Default_Conditions;

      procedure Add (Test : Optional_Tree) is
      begin
         if Is_Null (Result) then
            Result := Test;
         elsif Not_Null (Test) then
            Result := Binary.Make
              (Binary.And_Then_Op, Result, Test, Source_Pos => Pos);
         end if;
      end Add;

      function Selected (Comp : Sym_Ptr) return Optional_Tree is
        (Selection.Make
           (Prefix => Unresolved_Copy (Value),
            Selector => Identifier.Make (Comp.Str, Pos)));

      function Has_Value (Comp : Sym_Ptr) return Boolean is
      --  Return True if the component has a default expression.  If the type
      --  has discriminants, then only its T@Init has this expression.
        (Is_Specified_Component (Its_Type, Sym_Name (Comp))
         or else
           (Not_Null (Comp.Definition)
            and then Tree_Ptr_Of (Comp.Definition).all in Obj_Decl.Tree
            and then Not_Null (Obj_Decl.Tree
              (Tree_Ptr_Of (Comp.Definition).all).Obj_Value)
            and then Subtree_Image (Obj_Decl.Tree
              (Tree_Ptr_Of (Comp.Definition).all).Obj_Value) /= "null"));

      procedure Add_Elements is
         Element : constant Optional_Tree := Id
           ("@Element_" & Ada.Strings.Fixed.Trim
              (Level'Image, Ada.Strings.Left), Pos);
         Test : constant Optional_Tree := Invariant_Test
           (Element,
            (if Find (Its_Type, "Row") /= null then Find (Its_Type, "Row")
             else Find (Its_Type, "Comp")),
            From, Pos, Applies, Default_Only, Level + 1);
         Iter : Optional_Tree;
      begin
         if Is_Null (Test) then
            return;
         end if;
         Iter := Iterator.Make
           (Kind => Iterator.Each_Value,
            Name => Copy_Tree (Element),
            Is_Ref => True,
            Obj_Type => Null_Optional_Tree,
            Obj_Value => Unresolved_Copy (Value));
         Iterator.Add_Direction (Iter, For_Loop_Construct.Forward_Str);
         Add (For_Loop_Construct.Make
           (Source_Pos => Pos,
            Kind => For_Loop_Construct.Univ_Quantified_Expr,
            Iterators => Lists.Make ((1 => Iter)),
            Filter => Lists.Empty_List,
            Loop_Body => Test));
      end Add_Elements;

      procedure Add_Components is
         Comp : Sym_Ptr;
         Test : Optional_Tree;
         Is_Present : Optional_Tree;
      begin
         for I in 1 .. Integer'Last loop
            Comp := Nth_Component (Its_Type, I);
            exit when Comp = null;
            if (for all C of Sym_Name (Comp) => C /= '@')
              and then not (Default_Only and then Has_Value (Comp))
            then
               Test := Invariant_Test
                 (Selected (Comp), Symbol_Type (Comp), From, Pos, Applies,
                  Default_Only, Level);
               if Not_Null (Test) then
                  Is_Present := Presence_Test (Its_Type, I, Value, From, Pos);
                  Add (if Is_Null (Is_Present) then Test
                       else Binary.Make
                         (Binary.Or_Else_Op,
                          Unary.Make
                            (Operator => Unary.Not_Op, Operand => Is_Present),
                          Test, Source_Pos => Pos));
               end if;
            end if;
         end loop;
      end Add_Components;
   begin
      if Default_Only and then PSC.Ada_Aspects.Has_Default_Conditions
        and then Sym /= null and then Sym.Kind = Type_Sym_Kind
        and then not Is_Abstract_Type (Sym)
      then
         for Owner of Formal_Owners (Sym) loop
            Add (Call
              (Reference_To
                 (Hidden (Owner, "Default_Condition_Upheld"), From, Pos),
               Lists.Make
                 ((1 =>
                     (if Declared_Type (Owner) = Its_Type
                      then Unresolved_Copy (Value)
                      else Call
                        (Reference_To (Owner, From, Pos),
                         Lists.Make ((1 => Unresolved_Copy (Value))), Pos)))),
               Pos));
         end loop;
      end if;
      if Its_Type = null or else Its_Type.Kind /= Type_Sym_Kind
        or else Its_Type.Enclosing_Region = null
        or else not Is_Strict_Ada_Region (Its_Type.Enclosing_Region)
      then
         return Result;
      end if;
      if Default_Only then
         Known := Known_Defaults.Find (Its_Type);
      else
         Known := Known_Parts.Find (Its_Type);
      end if;
      if Sym_Flags.Has_Element (Known)
        and then not Sym_Flags.Element (Known)
      then
         return Result;
      end if;
      if Default_Only then
         Add_Default_Conditions;
      end if;
      if not (Default_Only and then
                Hidden (Its_Type, "Unknown_Discriminants") /= null)
        and then
          (Has_Invariant (Its_Type) or else Class_Invariants (Its_Type) > 0)
        and then (Applies = null or else Applies (Its_Type))
      then
         if Has_Invariant (Its_Type) then
            Add (Call
              (Reference_To (Hidden (Its_Type, "Upheld"), From, Pos),
               Lists.Make ((1 => Unresolved_Copy (Value))), Pos));
         end if;
         Add_Instances ("Class_Holds", Class_Invariants (Its_Type));
      end if;
      if Is_Array (Its_Type) then
         Add_Elements;
      elsif not Is_Scalar (Its_Type) and then Is_Record (Its_Type) then
         Add_Components;
      end if;
      if Applies = null then
         if Default_Only then
            Known_Defaults.Include (Its_Type, Not_Null (Result));
         else
            Known_Parts.Include (Its_Type, Not_Null (Result));
         end if;
      end if;
      return Result;
   end Invariant_Test;

   function Default_Test
     (Object : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr;
      Pos : Position) return Optional_Tree is
     (Invariant_Test (Object, Sym, From, Pos, Default_Only => True));

   function With_Test
     (Value, Test : Optional_Tree; Pos : Position;
      Mark : Optional_Tree := Null_Optional_Tree) return Optional_Tree is
     (if Is_Null (Test) then Value
      else For_Loop_Construct.Make_Declare
        (Prologue => Lists.Make
           ((Obj_Decl.Make
               (Name => Identifier.Tree
                  (Tree_Ptr_Of (Id (Checked_Name, Pos)).all),
                Is_Var => False,
                Is_Const => True,
                Is_Ref => False,
                Is_Optional => False,
                Obj_Type => Mark,
                Obj_Value => Value),
             Annotation.Make (Lists.Make ((1 => Test))))),
         Value => Id (Checked_Name, Pos),
         Source_Pos => Pos));

   function Upheld_Default
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr)
      return Optional_Tree is
      Pos : Position;
   begin
      if not PSC.Ada_Aspects.Has_Conditions or else Is_Null (Value) then
         return Value;
      end if;
      Pos := Find_Source_Pos (Value);
      return With_Test
        (Value, Default_Test (Id (Checked_Name, Pos), Sym, From, Pos), Pos);
   end Upheld_Default;

   function Upheld_Input
     (Value : Optional_Tree; Sym : Sym_Ptr; From : Region_Ptr)
      return Optional_Tree is
      Pos : constant Position := Find_Source_Pos (Value);
   begin
      return
        (if not PSC.Ada_Aspects.Has_Invariants or else Sym = null then Value
         else With_Test
           (Value, Invariant_Test (Id (Checked_Name, Pos), Sym, From, Pos),
            Pos));
   end Upheld_Input;

   function Read_Test
     (Name, Object : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
      Sym : Sym_Ptr;
   begin
      if not PSC.Ada_Aspects.Has_Invariants or else Is_Null (Name)
        or else Tree_Ptr_Of (Name).all not in Property.Tree
        or else Is_Null (Property.Tree (Tree_Ptr_Of (Name).all).Property_Id)
        or else Ada.Characters.Handling.To_Lower (Subtree_Image
          (Property.Tree (Tree_Ptr_Of (Name).all).Property_Id)) /= "@read"
        or else Is_Class_Wide
          (Property.Tree (Tree_Ptr_Of (Name).all).Operand)
      then
         return Null_Optional_Tree;
      end if;
      Sym := Type_Symbol (Property.Tree (Tree_Ptr_Of (Name).all).Operand, From);
      return
        (if Sym = null then Null_Optional_Tree
         else Invariant_Test (Object, Sym, From, Pos));
   end Read_Test;

   function Constant_Test
     (Object : Optional_Tree; Sym, Object_Sym : Sym_Ptr; Pos : Position)
      return Optional_Tree is
      From : constant Region_Ptr := Object_Sym.Enclosing_Region;

      function Applies (Its_Type : Sym_Ptr) return Boolean is
        (Is_Boundary (Its_Type, From));
   begin
      return
        (if not PSC.Ada_Aspects.Has_Invariants then Null_Optional_Tree
         else Invariant_Test (Object, Sym, From, Pos, Applies'Access));
   end Constant_Test;

   function Is_Inside (Region : Region_Ptr; Its_Type : Sym_Ptr)
     return Boolean is
   --  Return True if Region is in the immediate scope of Its_Type
      Next : Region_Ptr := Region;
   begin
      while Next /= null loop
         if Next = Its_Type.Enclosing_Region
           or else (Next.Syms /= null
                    and then Next.Syms = Its_Type.Enclosing_Region.Syms)
         then
            return True;
         end if;
         Next := Next.Enclosing_Region;
      end loop;
      return False;
   end Is_Inside;

   function Own_Test
     (Object : Optional_Tree; Its_Type : Sym_Ptr; From : Region_Ptr;
      Pos : Position) return Optional_Tree is
   --  Return a test of the invariants of Its_Type, not of those of the parts
      function Applies (Sym : Sym_Ptr) return Boolean is (Sym = Its_Type);
   begin
      return Invariant_Test (Object, Its_Type, From, Pos, Applies'Access);
   end Own_Test;

   function As_View
     (Object : Optional_Tree; Its_Type : Sym_Ptr; From : Region_Ptr;
      Pos : Position) return Optional_Tree is
   --  Return Its_Type (Object), without any checks
   begin
      return Result : constant Optional_Tree := Call
        (Reference_To (Its_Type, From, Pos),
         Lists.Make ((1 => Unresolved_Copy (Object))), Pos)
      do
         Invocation.Tree (Tree_Ptr_Of (Result).all).Is_View := True;
      end return;
   end As_View;

   procedure Add_Conjunct
     (Test : Optional_Tree; Pos : Position; To : in out Optional_Tree) is
   begin
      if Is_Null (To) then
         To := Test;
      elsif Not_Null (Test) then
         To := Binary.Make
           (Binary.And_Then_Op, To, Test, Source_Pos => Pos);
      end if;
   end Add_Conjunct;

   function Test_After_View
     (Object : Optional_Tree; Target : Sym_Ptr; Is_Inherited : Boolean;
      From : Region_Ptr; Pos : Position) return Optional_Tree
   is
      Source : constant Sym_Ptr := Declared_Type (Subtype_Of (Object, From));
      Last : constant Sym_Ptr := Declared_Type (Target);
      Next : Sym_Ptr := Source;
      Result : Optional_Tree;
   begin
      if not PSC.Ada_Aspects.Has_Invariants or else Source = null
        or else Last = null
      then
         return Null_Optional_Tree;
      end if;
      for I in 1 .. Max_Chain loop
         if Next = null or else Next.Enclosing_Region = null
           or else not Is_Strict_Ada_Region (Next.Enclosing_Region)
         then
            return Null_Optional_Tree;
            --  Target is not an ancestor
         end if;
         exit when Next = Last;
         if not Is_Inside (From, Next)
           or else
             (Is_Inherited and then Hidden (Next, "Private_Extension") /= null)
           --  Within the scope, an operation that is inherited in the
           --  private part might be meant
         then
            Add_Conjunct
              (Own_Test
                 ((if Next = Source then Object
                   else As_View (Object, Next, From, Pos)),
                  Next, From, Pos), Pos, To => Result);
         end if;
         Next := Declared_Type (Record_Parent (Next));
      end loop;
      return Result;
   end Test_After_View;

   function Class_Mark (Prefix : Optional_Tree) return Optional_Tree is
   --  Return T for T'Class, and otherwise a null tree
     (if Is_Null (Prefix) then Null_Optional_Tree
      elsif Is_Class_Wide (Prefix)
      then Property.Tree (Tree_Ptr_Of (Prefix).all).Operand
      elsif Tree_Ptr_Of (Prefix).all in Qualifier.Tree
        and then Qualifier.Tree
          (Tree_Ptr_Of (Prefix).all).Qualifiers (Qualifier.Is_Polymorphic)
      then Qualifier.Tree (Tree_Ptr_Of (Prefix).all).Operand
      else Null_Optional_Tree);

   function Is_Conversion (OT : Optional_Tree; From : Region_Ptr)
     return Boolean is
   --  Return True for T (X) and T'Class (X)
   begin
      if Is_Null (OT) or else Tree_Ptr_Of (OT).all not in Invocation.Tree then
         return False;
      end if;
      declare
         T : Invocation.Tree renames Invocation.Tree (Tree_Ptr_Of (OT).all);
      begin
         return Invocation."/=" (T.Kind, Invocation.Class_Aggregate)
           and then Not_Null (T.Prefix)
           and then Lists.Length (T.Operands) = 1
           and then Not_Null (Lists.Nth_Element (T.Operands, 1))
           and then Tree_Ptr_Of (Lists.Nth_Element (T.Operands, 1)).all
                      not in Reference.Tree
           and then not Is_Interval (Lists.Nth_Element (T.Operands, 1))
           and then
             (Not_Null (Class_Mark (T.Prefix))
              or else Type_Symbol (T.Prefix, From) /= null);
      end;
   end Is_Conversion;

   function Conversion_Test
     (Conv, Result : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
   --  Return the test for Conv, where Result is a name for its value
   begin
      if not PSC.Ada_Aspects.Has_Invariants or else Is_In_Invariant (From)
        or else not Is_Conversion (Conv, From)
      then
         return Null_Optional_Tree;
      end if;
      declare
         T : Invocation.Tree renames Invocation.Tree (Tree_Ptr_Of (Conv).all);
         Mark : constant Optional_Tree := Class_Mark (T.Prefix);
         Next : Sym_Ptr;
         Test : Optional_Tree;
      begin
         if Is_Null (Mark) then
            Next := Declared_Type (Type_Symbol (T.Prefix, From));
            return (if Next = null then Null_Optional_Tree
                    else Own_Test (Result, Next, From, Pos));
         end if;
         --  RM 7.3.2 (20.1/4)
         Next := Declared_Type
           (Subtype_Of (Lists.Nth_Element (T.Operands, 1), From));
         for I in 1 .. Max_Chain loop
            exit when Next = null or else Next.Enclosing_Region = null
              or else not Is_Strict_Ada_Region (Next.Enclosing_Region);
            if Is_Inside (From, Next) and then Is_Tagged (Next)
              and then not Is_Abstract_Type (Next)
            then
               Add_Conjunct
                 (Own_Test (As_View (Result, Next, From, Pos), Next, From, Pos),
                  Pos, To => Test);
            end if;
            Next := Declared_Type (Record_Parent (Next));
         end loop;
         return Test;
      end;
   end Conversion_Test;

   function Upheld_Conversion
     (Conv, Value : Optional_Tree; From : Region_Ptr) return Optional_Tree is
      Pos : constant Position := Find_Source_Pos (Conv);
      Test : constant Optional_Tree :=
        Conversion_Test (Conv, Id (Checked_Name, Pos), From, Pos);
   begin
      return (if Is_Null (Test) then Null_Optional_Tree
              else With_Test (Value, Test, Pos));
   end Upheld_Conversion;

   function View_Test
     (Conv : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
      Name : Optional_Tree;
   begin
      if not PSC.Ada_Aspects.Has_Invariants
        or else not Is_Conversion (Conv, From)
      then
         return Null_Optional_Tree;
      end if;
      Name := Unresolved_Copy (Conv);
      Invocation.Tree (Tree_Ptr_Of (Name).all).Is_View := True;
      return Conversion_Test (Conv, Name, From, Pos);
   end View_Test;

   procedure Mark_View (Name : Optional_Tree; From : Region_Ptr) is
      Next : Optional_Tree := Name;
   begin
      for I in 1 .. Max_Chain loop
         exit when Is_Null (Next);
         if Tree_Ptr_Of (Next).all in Selection.Tree then
            Next := Selection.Tree (Tree_Ptr_Of (Next).all).Prefix;
         elsif Tree_Ptr_Of (Next).all in Reference.Tree then
            Next := Reference.Tree (Tree_Ptr_Of (Next).all).Referent;
         elsif Is_Conversion (Next, From) then
            Invocation.Tree (Tree_Ptr_Of (Next).all).Is_View := True;
            Next := Lists.Nth_Element
              (Invocation.Tree (Tree_Ptr_Of (Next).all).Operands, 1);
         elsif Tree_Ptr_Of (Next).all in Invocation.Tree then
            Next := Invocation.Tree (Tree_Ptr_Of (Next).all).Prefix;
         else
            exit;
         end if;
      end loop;
   end Mark_View;

   procedure Mark_Views (Stmt : Optional_Tree; From : Region_Ptr) is
   begin
      if Is_Null (Stmt) then
         null;
      elsif Tree_Ptr_Of (Stmt).all in Assign_Stmt.Tree then
         Mark_View (Assign_Stmt.Tree (Tree_Ptr_Of (Stmt).all).LHS, From);
      elsif Tree_Ptr_Of (Stmt).all in Invocation.Tree then
         Mark_View (Invocation.Tree (Tree_Ptr_Of (Stmt).all).Prefix, From);
         for I in 1 .. Lists.Length
           (Invocation.Tree (Tree_Ptr_Of (Stmt).all).Operands)
         loop
            Mark_View
              (Lists.Nth_Element
                 (Invocation.Tree (Tree_Ptr_Of (Stmt).all).Operands, I), From);
         end loop;
      elsif Tree_Ptr_Of (Stmt).all in Selection.Tree then
         Mark_View (Stmt, From);
         --  A call without parentheses
      end if;
   end Mark_Views;

   function Depends_On_Inputs_Only (Op : Operation.Tree) return Boolean is
     (Lists.Is_Empty (Op.Operation_Outputs)
      and then
        (for all I in 1 .. Lists.Length (Op.Operation_Inputs) =>
           Tree_Ptr_Of (Lists.Nth_Element (Op.Operation_Inputs, I)).all not in
             Param_Decl.Tree
           or else Param_Decl.Tree (Tree_Ptr_Of
             (Lists.Nth_Element (Op.Operation_Inputs, I)).all).Kind not in
               Param_Decl.Var_Param | Param_Decl.Ref_Var_Param));

   function At_Exit (Pos : Position) return Optional_Tree is
     (Property.Make
        (Operand => Standard_True (Pos),
         Property_Id => Id ("@Old", Pos),
         Source_Pos => Pos));

   function Accepted_Operation
     (Op : Operation.Tree; From : Region_Ptr) return Sym_Ptr is
      Sym : constant Sym_Ptr :=
        (if Is_Null (Op.Accepted_Entry) then null
         else Name_Symbol (Op.Accepted_Entry, From));
   begin
      return (if Sym /= null and then Not_Null (Sym.Definition)
                and then Tree_Ptr_Of (Sym.Definition).all in Operation.Tree
              then Sym else null);
   end Accepted_Operation;

   function Boundary_Test
     (Op : Operation.Tree; Op_Region, From : Region_Ptr)
      return Optional_Tree is
      Accepted : constant Sym_Ptr := Accepted_Operation (Op, From);
      Decl_Region : constant Region_Ptr :=
        (if Accepted = null then From else Accepted.Enclosing_Region);
      Place : constant Package_Part :=
        (if Accepted = null then Op.Place
         else Tree_Ptr_Of (Accepted.Definition).Place);
      --  Those of the entry if Op is the body of an accept statement
      Pos : Position;
      Result : Optional_Tree;
      Is_Procedure : constant Boolean :=
        Lists.Is_Empty (Op.Operation_Outputs);

      function Is_Primitive_Of (Its_Type : Sym_Ptr) return Boolean is
      --  Return True if a parameter or the result is of Its_Type, or of an
      --  access type that designates it.  Op is declared next to the type.
         function Is_Its_Type (Mark : Optional_Tree) return Boolean is
           (Declared_Type (Type_Symbol (Mark, Op_Region)) = Its_Type
            or else Declared_Type (Designated_By (Mark, Op_Region)) =
              Its_Type);
      begin
         return
           (for some I in 1 .. Lists.Length (Op.Operation_Inputs) =>
              Is_Its_Type
                (Param_Type (Lists.Nth_Element (Op.Operation_Inputs, I))))
           or else
             (for some I in 1 .. Lists.Length (Op.Operation_Outputs) =>
                Is_Its_Type
                  (Param_Type (Lists.Nth_Element (Op.Operation_Outputs, I))));
      end Is_Primitive_Of;

      function Overrides_Visible return Boolean is
      --  Return True if Op overrides an inherited operation that is visible
      --  outside the package
         Result : Boolean := False;

         procedure Check (Old : Sym_Ptr) is
         begin
            Result := Result
              or else Tree_Ptr_Of (Old.Definition).Place = Visible_Part;
         end Check;
      begin
         if Op.Sem_Info /= null
           and then Sem_Ptr (Op.Sem_Info).Associated_Symbol /= null
         then
            Visit_Overridden
              (Sem_Ptr (Op.Sem_Info).Associated_Symbol, Check'Access);
         end if;
         return Result;
      end Overrides_Visible;

      function Applies (Its_Type : Sym_Ptr) return Boolean is
      --  Return True if Op is a boundary entity for Its_Type
         Unit : constant Optional_Tree := Module_Of (Its_Type);
         Is_Next_To_It : constant Boolean :=
           Decl_Region = Its_Type.Enclosing_Region
             or else (Decl_Region.Syms /= null
                      and then Decl_Region.Syms =
                        Its_Type.Enclosing_Region.Syms);
      begin
         return
           (if Place = Private_Part
            then Is_Next_To_It and then Is_Primitive_Of (Its_Type)
              and then Overrides_Visible
            else Is_Boundary (Its_Type, Decl_Region)
              and then
                --  For a record extension only primitive operations count
                (Has_Invariant (Its_Type)
                 or else Hidden (Its_Type, "Partial_View") /= null
                 or else Is_Null (Unit)
                 or else (Is_Next_To_It and then Is_Primitive_Of (Its_Type))));
      end Applies;

      function Target_Of (Its_Type : Optional_Tree) return Sym_Ptr is
      --  Return the designated type if Its_Type is an access type
         Sym : constant Sym_Ptr := Type_Symbol (Its_Type, Op_Region);
      begin
         return (if Sym = null then Designated_By (Its_Type, Op_Region)
                 else Designated_Type (Sym));
      end Target_Of;

      procedure Add (Value, Its_Type : Optional_Tree) is
      --  Add the test for a parameter or the result
         Test : Optional_Tree;
         Target : constant Sym_Ptr := Target_Of (Its_Type);
      begin
         if Target /= null then
            Test := Invariant_Test
              (Call (Id ("""deref""", Pos),
                     Lists.Make ((1 => Unresolved_Copy (Value))), Pos),
               Target, Op_Region, Pos, Applies'Access);
            if Not_Null (Test) then
               Test := Binary.Make
                 (Binary.Or_Else_Op,
                  Unary.Make
                    (Operator => Unary.Is_Null_Op,
                     Operand => Unresolved_Copy (Value)),
                  Test, Source_Pos => Pos);
            end if;
         else
            Test := Invariant_Test
              (Value, Type_Symbol (Its_Type, Op_Region), Op_Region, Pos,
               Applies'Access);
         end if;
         if Is_Null (Result) then
            Result := Test;
         elsif Not_Null (Test) then
            Result := Binary.Make
              (Binary.And_Then_Op, Result, Test, Source_Pos => Pos);
         end if;
      end Add;
   begin
      if Place not in Visible_Part | Private_Part or else Is_Null (Op.Name)
        or else Tree_Ptr_Of (Op.Name).all not in Identifier.Tree
        or else Op.Is_Abstract or else Op.Is_Import
        or else Not_Null (Op.Op_Equiv)
        or else
          (Accepted = null
           and then (for some C of Subtree_Image (Op.Name) => C = '@')
           and then Ada.Strings.Fixed.Index
             (Subtree_Image (Op.Name), "@Body@") = 0)
        --  The body of an entry or a protected operation is checked, as the
        --  check belongs to the protected action
      then
         return Null_Optional_Tree;
      end if;
      Pos := Find_Source_Pos (Op.Name);
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         declare
            Item : constant Optional_Tree :=
              Lists.Nth_Element (Op.Operation_Inputs, I);
         begin
            if Tree_Ptr_Of (Item).all in Param_Decl.Tree
              and then Not_Null
                (Param_Decl.Tree (Tree_Ptr_Of (Item).all).Name)
              and then (for all C of Subtree_Image
                (Param_Decl.Tree (Tree_Ptr_Of (Item).all).Name) => C /= '@')
            then
               declare
                  Param : Param_Decl.Tree renames
                    Param_Decl.Tree (Tree_Ptr_Of (Item).all);
               begin
                  if Is_Procedure
                    or else Param.Kind in
                      Param_Decl.Var_Param | Param_Decl.Ref_Var_Param
                    or else Target_Of (Param.Param_Type) /= null
                  then
                     Add
                       (Id (Subtree_Image (Param.Name), Pos),
                        Param.Param_Type);
                  end if;
               end;
            end if;
         end;
      end loop;
      if not Is_Procedure then
         declare
            Item : constant Optional_Tree :=
              Lists.Nth_Element (Op.Operation_Outputs, 1);
         begin
            if Tree_Ptr_Of (Item).all in Param_Decl.Tree then
               Add
                 (Property.Make
                    (Operand => Copy_Tree (Op.Name),
                     Property_Id => Id ("@Result", Pos),
                     Source_Pos => Pos),
                  Param_Decl.Tree (Tree_Ptr_Of (Item).all).Param_Type);
            end if;
         end;
      end if;
      if not Is_Procedure and then Not_Null (Result)
        and then Ada.Strings.Fixed.Index
          (Subtree_Image (Result), "'Result") = 0
      then
         --  Avoid the warning about a postcondition without outputs
         Result := Binary.Make
           (Binary.And_Then_Op, At_Exit (Pos), Result, Source_Pos => Pos);
      end if;
      return Result;
   end Boundary_Test;

   -------------
   -- Streams --
   -------------

   function Ada_Streams return Sym_Ptr is
     (Lookup_Standalone_Item
        (Library_Region,
         Qualified_Name.Make
           (Prefix => Identifier.Make ("Ada"),
            Id => Identifier.Make ("Streams"))));

   function Stream_Attribute
     (Name : Optional_Tree; Operands : Lists.List; From : Region_Ptr;
      Pos : Position) return Optional_Tree
   is
      function Attribute_Of (OT : Optional_Tree) return String is
        (if Not_Null (OT) and then Tree_Ptr_Of (OT).all in Property.Tree
         then Ada.Characters.Handling.To_Lower
           (Strings.To_String (Identifier.Tree (Tree_Ptr_Of
              (Property.Tree (Tree_Ptr_Of (OT).all).Property_Id).all).Str))
         else "");

      function Core (Id_Str : String) return Optional_Tree is
        (Qualified_Name.Make
           (Prefix => Qualified_Name.Make
              (Prefix => Id ("A2X", Pos), Id => Id ("Core", Pos)),
            Id => Id (Id_Str, Pos)));

      function Is_Tagged (Sym : Sym_Ptr) return Boolean is
        (Sym.Sem_Info /= null
         and then
           ((Sym.Sem_Info.all in Module_Semantic_Info'Class
             and then Module_Sem_Ptr (Sym.Sem_Info).Is_Tagged)
            or else
              (Sym.Sem_Info.all in Type_Semantic_Info'Class
               and then Type_Sem_Ptr (Sym.Sem_Info).Associated_Module /= null
               and then
                 Type_Sem_Ptr (Sym.Sem_Info).Associated_Module.Is_Tagged)));

      Attribute : constant String := Attribute_Of (Name);
      Mark : Optional_Tree;
      Is_Class : Boolean;
      Sym, Its_Owner, Streams : Sym_Ptr;
   begin
      if Attribute not in "@read" | "@write" | "@input" | "@output"
        or else Lists.Length (Operands) /=
          (if Attribute = "@input" then 1 else 2)
      then
         return Null_Optional_Tree;
      end if;
      Mark := Property.Tree (Tree_Ptr_Of (Name).all).Operand;
      Is_Class := Attribute_Of (Mark) = "@class";
      if Is_Class then
         Mark := Property.Tree (Tree_Ptr_Of (Mark).all).Operand;
      elsif Is_Class_Wide (Mark) then
         Is_Class := True;
         Mark := Qualifier.Unqualified_Tree (Mark);
      end if;
      Sym := Type_Symbol (Mark, From);
      if Sym = null then
         return Null_Optional_Tree;
      end if;

      declare
         Kind : constant String :=
           Attribute (Attribute'First + 1 .. Attribute'Last);
         Suffix : constant String :=
           (if Is_Class then "class_stream_" else "stream_") & Kind;
         Actuals : Lists.List := Lists.Make
           ((1 => Lists.Nth_Element (Operands, 1)));
         Result, Prototype : Optional_Tree;
         Num_Rows : Natural := 0;
         --  Number of dimensions after the first one, if the array type is
         --  unconstrained
      begin
         Its_Owner := Owner (Sym, Suffix);
         if Its_Owner /= null
           and then (not Crosses_New_Type (Sym, Suffix)
                     or else (not Is_Class and then not Is_Tagged (Sym)))
         then
            --  Specified by the user, perhaps for the parent type
            for I in 2 .. Lists.Length (Operands) loop
               Lists.Append
                 (Actuals,
                  (if Crosses_New_Type (Sym, Suffix)
                   then Call (Reference_To (Its_Owner, From, Pos),
                              Lists.Make
                                ((1 =>
                                    (if Is_Aggregate
                                       (Lists.Nth_Element (Operands, I))
                                     then Qualified
                                       (Reference_To (Sym, From, Pos),
                                        Lists.Nth_Element (Operands, I), Pos)
                                     else Lists.Nth_Element
                                       (Operands, I)))), Pos)
                   else Lists.Nth_Element (Operands, I)));
            end loop;
            Result := Call
              (Reference_To (Hidden (Its_Owner, Suffix), From, Pos), Actuals,
               Pos);
            return
              (if Kind = "input" and then Crosses_New_Type (Sym, Suffix)
               then Call (Reference_To (Sym, From, Pos),
                          Lists.Make ((1 => Result)), Pos)
               else Result);
         end if;

         Streams := Ada_Streams;
         if Streams = null or else Streams.Nested_Region = null then
            return Null_Optional_Tree;
         end if;
         if not Is_Class and then Is_Array (Sym)
           and then Is_Null (Bound (Sym, "First", 1, From, Pos))
         then
            while Num_Rows < 100
              and then Find (Row_Type (Sym, Num_Rows + 1), "Row") /= null
            loop
               Num_Rows := Num_Rows + 1;
            end loop;
         end if;
         if Kind = "input" then
            if Is_Class then
               Prototype := Id ("null", Pos);
            elsif Is_Array (Sym) then
               if Is_Null (Bound (Sym, "First", 1, From, Pos)) then
                  --  An array with one component
                  declare
                     First  : Optional_Tree;
                     Bounds : Lists.List;
                  begin
                     for I in 1 .. Num_Rows + 1 loop
                        First := Bound_Or_Base
                          (Find (Row_Type (Sym, I), "Index_1"), "First",
                           From, Pos);
                        Lists.Append
                          (Bounds, Binary.Make
                             (Binary.Closed_Interval_Op, First,
                              Copy_Tree (First), Source_Pos => Pos));
                     end loop;
                     Prototype := Constrained_Value
                       (Sym, "Init", Bounds, From, Pos);
                  end;
               end if;
            elsif Has_Discriminants (Sym)
              and then not Has_Default_Discriminants (Sym)
              and then not Is_Constrained (Sym)
            then
               Prototype := Id ("null", Pos);
            end if;
            if Is_Null (Prototype) then
               Prototype := Default_Value (Sym, From, Pos);
            end if;
            Lists.Append
              (Actuals, (if Is_Null (Prototype) then Id ("null", Pos)
                         else Prototype));
         elsif Kind /= "input" then
            Lists.Append (Actuals, Lists.Nth_Element (Operands, 2));
         end if;
         if Kind in "input" | "output" then
            Lists.Append
              (Actuals, Id
                 (Ada.Strings.Fixed.Trim
                    (Num_Rows'Image, Ada.Strings.Left), Pos));
         end if;
         return Call
           (Qualified_Name.Make
              (Prefix => Invocation.Make
                 (Kind => Invocation.Module_Instantiation,
                  Prefix => Core ("Stream_Support"),
                  Operands => Lists.Make
                    (((if Is_Class
                       then Qualifier.Qualify
                         (Qualifiers => (Qualifier.Is_Polymorphic => True,
                                         others => False),
                          Operand => Reference_To (Sym, From, Pos))
                       else Reference_To (Sym, From, Pos)),
                      Qualified_Name.Make
                        (Prefix => Invocation.Make
                           (Kind => Invocation.Module_Instantiation,
                            Prefix => Core ("Access_Values"),
                            Operands => Lists.Make
                              ((1 => Qualifier.Qualify
                                  (Qualifiers =>
                                     (Qualifier.Is_Polymorphic => True,
                                      others => False),
                                   Operand => Reference_To
                                     (Lookup_In_Region
                                        (Streams.Nested_Region,
                                         Strings.String_Lookup
                                           ("Root_Stream_Type")),
                                      From, Pos)))),
                            Source_Pos => Pos),
                         Id => Id ("Access_Type", Pos)))),
                  Source_Pos => Pos),
               Id => Id ('"' & Kind & '"', Pos)),
            Actuals, Pos);
      end;
   end Stream_Attribute;

   procedure Evaluate
     (OT : Optional_Tree; From : Region_Ptr; Value : out Long_Long_Integer;
      Known : out Boolean; Depth : Natural := 0)
   is
      Left, Right : Long_Long_Integer;
      Sym : Sym_Ptr;
   begin
      Get_Static_Value (OT, Value, Known, In_Bound => True);
      if Known or else Is_Null (OT) or else Depth > 20 then
         return;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Binary.Tree
           and then Binary.Tree (T).Operator in Binary.Plus_Op
             | Binary.Minus_Op | Binary.Times_Op | Binary.Divide_Op
             | Binary.Power_Op
         then
            Evaluate
              (Binary.Tree (T).Left_Operand, From, Left, Known, Depth + 1);
            if Known then
               Evaluate
                 (Binary.Tree (T).Right_Operand, From, Right, Known,
                  Depth + 1);
            end if;
            if Known then
               case Binary.Tree (T).Operator is
                  when Binary.Plus_Op      => Value := Left + Right;
                  when Binary.Minus_Op => Value := Left - Right;
                  when Binary.Times_Op    => Value := Left * Right;
                  when Binary.Divide_Op   => Value := Left / Right;
                  when others             => Value := Left ** Natural (Right);
               end case;
            end if;
         elsif T in Unary.Tree
           and then Unary.Tree (T).Operator in Unary.Minus_Op
         then
            Evaluate (Unary.Tree (T).Operand, From, Value, Known, Depth + 1);
            Value := -Value;
         elsif T in Invocation.Tree
           and then Lists.Length (Invocation.Tree (T).Operands) = 1
           and then
             (Is_Null (Invocation.Tree (T).Prefix)
              or else Invocation.Tree (T).Kind = Invocation.Class_Aggregate)
         then
            --  In parentheses, or qualified
            Evaluate
              (Lists.Nth_Element (Invocation.Tree (T).Operands, 1), From,
               Value, Known, Depth + 1);
         elsif T in Identifier.Tree | Selection.Tree then
            Sym := Name_Symbol (OT, From);
            if Sym /= null and then Not_Null (Sym.Definition)
              and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
              and then Obj_Decl.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Is_Const
            then
               Evaluate
                 (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value,
                  Sym.Enclosing_Region, Value, Known, Depth + 1);
            end if;
         elsif T in Property.Tree then
            declare
               Attribute : constant String := Strings.To_String
                 (Identifier.Tree
                    (Tree_Ptr_Of (Property.Tree (T).Property_Id).all).Str);
               Result : constant Optional_Tree := Representation_Attribute
                 (Property.Tree (T).Operand, Attribute, From,
                  Property.Tree (T).Source_Pos);
            begin
               if Not_Null (Result) then
                  Evaluate (Result, From, Value, Known, Depth + 1);
               end if;
            end;
         end if;
      end;
   exception
      when Constraint_Error =>
         Known := False;
   end Evaluate;

   procedure Get_Bound
     (Const : Sym_Ptr; Value : out Long_Long_Integer; Known : out Boolean) is
   --  Get the value of the hidden constant Const for a bound, if it is static
   begin
      Value := 0;
      Known := False;
      if Const /= null and then Not_Null (Const.Definition)
        and then Tree_Ptr_Of (Const.Definition).all in Obj_Decl.Tree
      then
         Evaluate
           (Obj_Decl.Tree (Tree_Ptr_Of (Const.Definition).all).Obj_Value,
            Const.Enclosing_Region, Value, Known);
      end if;
   end Get_Bound;

   function Index_Range (Sym : Sym_Ptr; Dimension : Positive)
     return Static_Subtype is
      Image : constant String := Positive'Image (Dimension);
      Num   : constant String := "_" & Image (Image'First + 1 .. Image'Last);
      First : Sym_Ptr := Find (Sym, "First" & Num);
      Last  : Sym_Ptr := Find (Sym, "Last" & Num);
      --  From an index constraint, or for dimension 1
      Low, High : Long_Long_Integer;
      Low_Known, High_Known : Boolean;
   begin
      if Find (Sym, "Constraint") /= null then
         return (Is_Known => False, Values => <>);
      elsif First = null then
         First := Find (Row_Type (Sym, Dimension), "First_1");
         Last := Find (Row_Type (Sym, Dimension), "Last_1");
      end if;
      if First /= null
        and then Tree_Ptr_Of (Obj_Decl.Tree
          (Tree_Ptr_Of (First.Definition).all).Obj_Value).all in Property.Tree
      then
         --  It is the range of a subtype; see Declare_Array
         declare
            Value : Property.Tree renames Property.Tree
              (Tree_Ptr_Of (Obj_Decl.Tree
                 (Tree_Ptr_Of (First.Definition).all).Obj_Value).all);
         begin
            if Subtree_Image (Value.Property_Id) = "@First"
              and then Type_Symbol (Value.Operand, First.Enclosing_Region)
                /= null
            then
               return Static_Values
                 (Type_Symbol (Value.Operand, First.Enclosing_Region));
            end if;
         end;
      end if;
      Get_Bound (First, Low, Low_Known);
      Get_Bound (Last, High, High_Known);
      return Result : Static_Subtype do
         Result.Is_Known := Low_Known and High_Known;
         if Result.Is_Known and then Low <= High then
            Result.Values.Append
              (Value_Range'(Static_Integer (Low), Static_Integer (High)));
         end if;
      end return;
   end Index_Range;

   function Have_Same_Index_Ranges (Left, Right : Sym_Ptr) return Boolean is
      Left_Range, Right_Range : Static_Subtype;
      use type Value_Set;
   begin
      for I in 1 .. Max_Chain loop
         Left_Range := Index_Range (Left, I);
         Right_Range := Index_Range (Right, I);
         if Left_Range.Is_Known and then Right_Range.Is_Known
           and then Left_Range.Values /= Right_Range.Values
         then
            return False;
         end if;
         exit when Find (Row_Type (Left, I), "Row") = null
           or else Find (Row_Type (Right, I), "Row") = null;
      end loop;
      return True;
   end Have_Same_Index_Ranges;

   procedure Get_Static_Range
     (Sym : Sym_Ptr; Low, High : out Long_Long_Integer; Known : out Boolean) is
   --  Get the bounds of a discrete subtype of strict Ada, if they are static
      High_Known : Boolean := False;
      Next : Sym_Ptr := Sym;
   begin
      Low := 0;
      High := 0;
      Known := False;
      if Is_Real (Sym) then
         return;
      elsif Find (Sym, "First") /= null then
         Get_Bound (Find (Sym, "First"), Low, Known);
         Get_Bound (Find (Sym, "Last"), High, High_Known);
         Known := Known and High_Known;
         return;
      end if;
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Sym_Name (Next) in "Natural" | "Positive"
           and then Next.Enclosing_Region.Associated_Symbol /= null
           and then
             Sym_Name (Next.Enclosing_Region.Associated_Symbol) = "Standard"
         then
            High := Long_Long_Integer'Last;
            Known := True;
            return;
         elsif Not_Null (Next.Definition)
           and then Tree_Ptr_Of (Next.Definition).all in Type_Decl.Tree
           and then Not_Null
             (Type_Decl.Tree (Tree_Ptr_Of (Next.Definition).all).Type_Definition)
           and then Tree_Ptr_Of (Type_Decl.Tree
             (Tree_Ptr_Of (Next.Definition).all).Type_Definition).all
               in Qualified_Name.Tree
         then
            --  A2X.Core.Integers<Low .. High>.Integer, and so on
            declare
               Module_Name : constant Optional_Tree := Qualified_Name.Tree
                 (Tree_Ptr_Of (Type_Decl.Tree
                    (Tree_Ptr_Of (Next.Definition).all).Type_Definition).all).Prefix;
            begin
               if Not_Null (Module_Name)
                 and then Tree_Ptr_Of (Module_Name).all in Invocation.Tree
                 and then Lists.Length (Invocation.Tree
                   (Tree_Ptr_Of (Module_Name).all).Operands) = 1
               then
                  declare
                     Inst : Invocation.Tree renames
                       Invocation.Tree (Tree_Ptr_Of (Module_Name).all);
                     Operand : constant Optional_Tree :=
                       Lists.Nth_Element (Inst.Operands, 1);
                     Its_Name : constant String := Subtree_Image (Inst.Prefix);
                     function Ends_With (Str : String) return Boolean is
                       (Its_Name'Length > Str'Length
                        and then Its_Name
                          (Its_Name'Last - Str'Length + 1 .. Its_Name'Last) =
                            Str);
                  begin
                     if Ends_With ("Integers")
                       and then Tree_Ptr_Of (Operand).all in Binary.Tree
                     then
                        Evaluate
                          (Binary.Tree (Tree_Ptr_Of (Operand).all)
                             .Left_Operand, Next.Enclosing_Region, Low, Known);
                        Evaluate
                          (Binary.Tree (Tree_Ptr_Of (Operand).all)
                             .Right_Operand, Next.Enclosing_Region, High,
                           High_Known);
                        Known := Known and High_Known;
                     elsif Ends_With ("Modulars") then
                        Evaluate
                          (Operand, Next.Enclosing_Region, High, Known);
                        High := High - 1;
                     elsif Ends_With ("Enums")
                       and then Tree_Ptr_Of (Operand).all in Invocation.Tree
                     then
                        High := Long_Long_Integer
                          (Lists.Length (Invocation.Tree
                             (Tree_Ptr_Of (Operand).all).Operands)) - 1;
                        Known := True;
                     end if;
                  end;
               end if;
               return;
            end;
         end if;
         Next := Parent (Next);
      end loop;
   end Get_Static_Range;

   function Value_Size (Sym : Sym_Ptr) return Natural is
      Low, High : Long_Long_Integer;
      Known : Boolean;
      Is_Negative : Boolean;
      Result : Natural := 0;
   begin
      Get_Static_Range (Sym, Low, High, Known);
      if not Known or else High < Low then
         return 0;
      end if;
      Is_Negative := Low < 0;
      --  A negative number N needs as many bits as -N - 1
      High := Long_Long_Integer'Max
        (High, (if Is_Negative then -(Low + 1) else 0));
      while High > 0 loop
         Result := Result + 1;
         High := High / 2;
      end loop;
      return (if Is_Negative then Result + 1 else Natural'Max (1, Result));
   end Value_Size;

   function Stream_Bytes (Sym : Sym_Ptr) return Integer is
      First_Subtype : constant Sym_Ptr :=
        (if Sym.Kind = Type_Sym_Kind then Declared_Type (Sym) else null);
      --  All subtypes of a type have the same representation in a stream
      Next : Sym_Ptr := First_Subtype;
      Clause : Sym_Ptr;
      Low, High, Size : Long_Long_Integer;
      Known : Boolean;
      Bits, Bytes : Natural;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Sym_Name (Next) in "Character" | "Boolean" then
            return 1;
         elsif Sym_Name (Next) = "Wide_Character" then
            return 2;
         elsif Sym_Name (Next) = "Wide_Wide_Character" then
            return 4;
         end if;
         exit when not Is_Strict_Ada_Region (Next.Enclosing_Region);
         Next := Parent (Next);
      end loop;
      if First_Subtype = null or else First_Subtype.Enclosing_Region = null
        or else not Is_Strict_Ada_Region (First_Subtype.Enclosing_Region)
      then
         return 0;
      end if;
      Get_Static_Range (First_Subtype, Low, High, Known);
      if not Known then
         return 0;
      end if;
      Bits := Value_Size (First_Subtype);
      Bytes :=
        (if Bits <= 8 then 1 elsif Bits <= 16 then 2
         elsif Bits <= 32 then 4 else 8);
      Clause := Find (First_Subtype, "stream_size");
      if Clause /= null and then Not_Null (Clause.Definition)
        and then Tree_Ptr_Of (Clause.Definition).all in Obj_Decl.Tree
      then
         Evaluate
           (Obj_Decl.Tree (Tree_Ptr_Of (Clause.Definition).all).Obj_Value,
            Clause.Enclosing_Region, Size, Known);
         if Known and then Size mod 8 = 0
           and then Size in Long_Long_Integer (Bits) .. 64
         then
            Bytes := Natural (Size / 8);
         end if;
      end if;
      return (if Bytes = 8 then 0 elsif Low < 0 then -Bytes else Bytes);
   end Stream_Bytes;

   function Is_Concurrent_Operation
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
     (Not_Null (Concurrent_Call
        (Name, Lists.Empty_List, From, Find_Source_Pos (Name))));

   function Concurrent_Aspects
     (Name : Optional_Tree; From : Region_Ptr) return Lists.List
   is
      Call : constant Optional_Tree := Concurrent_Call
        (Name, Lists.Empty_List, From, Find_Source_Pos (Name));
      Sym : Sym_Ptr;
   begin
      if Not_Null (Call) then
         Sym := Name_Symbol
           (Invocation.Tree (Tree_Ptr_Of (Call).all).Prefix, From);
         if Sym /= null and then Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Operation.Tree
         then
            return Operation.Tree (Tree_Ptr_Of (Sym.Definition).all).Aspects;
         end if;
      end if;
      return Lists.Empty_List;
   end Concurrent_Aspects;

   function Module_Of (Sym : Sym_Ptr) return Optional_Tree is
   --  Return the declaration of the module for a type, or a null tree
      Unit : Sym_Ptr;
   begin
      if Sym /= null and then Sym.Enclosing_Region /= null then
         Unit := Lookup_In_Region (Sym.Enclosing_Region, Sym.Str);
         while Unit /= null loop
            if Unit.Kind = Module_Sym_Kind and then Not_Null (Unit.Definition)
              and then Tree_Ptr_Of (Unit.Definition).all in Module.Tree
              and then Module.Tree
                (Tree_Ptr_Of (Unit.Definition).all).Treat_As_Type
            then
               return Unit.Definition;
            end if;
            Unit := Next_Homonym_In_Region (Unit);
         end loop;
      end if;
      return Null_Optional_Tree;
   end Module_Of;

   function Param_Type (Param : Optional_Tree) return Optional_Tree is
     (if Tree_Ptr_Of (Param).all in Param_Decl.Tree
      then Param_Decl.Tree (Tree_Ptr_Of (Param).all).Param_Type
      else Null_Optional_Tree);

   function Is_For (Op_Sym, Its_Type : Sym_Ptr) return Boolean is
   --  Return True if a parameter of the operation is of the given type
      Inputs : Lists.List;
   begin
      if Op_Sym.Kind /= Operation_Sym_Kind
        or else Is_Null (Op_Sym.Definition)
        or else Tree_Ptr_Of (Op_Sym.Definition).all not in Operation.Tree
      then
         return False;
      end if;
      Inputs := Operation.Tree
        (Tree_Ptr_Of (Op_Sym.Definition).all).Operation_Inputs;
      return (for some I in 1 .. Lists.Length (Inputs) =>
        Not_Null (Param_Type (Lists.Nth_Element (Inputs, I)))
        and then Type_Symbol
          (Param_Type (Lists.Nth_Element (Inputs, I)),
           Op_Sym.Enclosing_Region) = Its_Type);
   end Is_For;

   procedure Visit_Overridden
     (Op_Sym : Sym_Ptr;
      Action : not null access procedure (Old : Sym_Ptr))
   is
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Op_Sym.Definition).all);

      procedure Visit_Ancestor (Sym : Sym_Ptr; Depth : Natural);
      --  Visit the operations of Sym and of its ancestors

      procedure Visit_Ancestors (Sym : Sym_Ptr; Depth : Natural) is
         Mod_Tree : constant Optional_Tree := Module_Of (Sym);
      begin
         Visit_Ancestor (Declared_Type (Record_Parent (Sym)), Depth);
         if Is_Null (Mod_Tree) then
            return;
         end if;
         declare
            Progenitors : constant Lists.List := Module.Tree
              (Tree_Ptr_Of (Mod_Tree).all).Implements_Interfaces;
         begin
            for I in 1 .. Lists.Length (Progenitors) loop
               declare
                  Item : constant Optional_Tree :=
                    Lists.Nth_Element (Progenitors, I);
               begin
                  Visit_Ancestor
                    (Declared_Type (Type_Symbol
                       ((if Tree_Ptr_Of (Item).all in Param_Decl.Tree
                         then Param_Type (Item) else Item),
                        Sym.Enclosing_Region)), Depth);
               end;
            end loop;
         end;
      end Visit_Ancestors;

      procedure Visit_Ancestor (Sym : Sym_Ptr; Depth : Natural) is
         Next : Sym_Ptr;

         function Is_Candidate (Old : Sym_Ptr) return Boolean is
           (Old /= Op_Sym and then Is_For (Old, Sym)
            and then Lists.Length (Operation.Tree
              (Tree_Ptr_Of (Old.Definition).all).Operation_Inputs) =
                Lists.Length (Op.Operation_Inputs));

         function Is_Def (Old : Sym_Ptr) return Boolean is
           (Operation.Tree (Tree_Ptr_Of (Old.Definition).all).Is_Def);

         function Is_Completion (Old : Sym_Ptr) return Boolean is
         --  Return True if Old is probably the body of another candidate,
         --  so that it does not have the aspects
            Other : Sym_Ptr :=
              (if Is_Def (Old)
               then Lookup_In_Region (Sym.Enclosing_Region, Op_Sym.Str)
               else null);
         begin
            while Other /= null loop
               if Is_Candidate (Other) and then not Is_Def (Other) then
                  return True;
               end if;
               Other := Next_Homonym_In_Region (Other);
            end loop;
            return False;
         end Is_Completion;
      begin
         if Sym = null or else Sym.Enclosing_Region = null
           or else Depth > 20
         then
            return;
         end if;
         Next := Lookup_In_Region (Sym.Enclosing_Region, Op_Sym.Str);
         while Next /= null loop
            if Is_Candidate (Next) and then not Is_Completion (Next) then
               Action (Next);
            end if;
            Next := Next_Homonym_In_Region (Next);
         end loop;
         Visit_Ancestors (Sym, Depth + 1);
      end Visit_Ancestor;

   begin
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         declare
            Mark : constant Optional_Tree :=
              Param_Type (Lists.Nth_Element (Op.Operation_Inputs, I));
            Sym : constant Sym_Ptr :=
              (if Is_Null (Mark) then null
               else Type_Symbol (Mark, Op_Sym.Enclosing_Region));
         begin
            if Sym /= null
              and then Sym.Enclosing_Region = Op_Sym.Enclosing_Region
            then
               Visit_Ancestors (Sym, 0);
               exit;
            end if;
         end;
      end loop;
   end Visit_Overridden;

   Companion_Suffix : constant String := "@Access";
   --  See With_Companions in ada_strict.y

   Timed_Suffix : constant String := "@Timed";
   --  See With_Timed_Calls in ada_strict.y

   Requeue_Suffix : constant String := "@Requeue";
   --  See With_Timed_Calls in ada_strict.y

   function Is_Requeue_Name (Name : String) return Boolean is
     (Name'Length > Requeue_Suffix'Length
        and then Ada.Strings.Fixed.Tail (Name, Requeue_Suffix'Length) =
          Requeue_Suffix);

   function Is_Timed_Name (Name : String) return Boolean is
     ((Name'Length > Timed_Suffix'Length
         and then Ada.Strings.Fixed.Tail (Name, Timed_Suffix'Length) =
           Timed_Suffix)
      or else Is_Requeue_Name (Name));

   package Companion_Name_Sets is new Ada.Containers.Indefinite_Ordered_Sets
     (String);
   Companion_Names : Companion_Name_Sets.Set;
   --  The names of all subprograms that have a companion.  Most calls are of
   --  other subprograms.

   function Is_Companion_Name (Name : String) return Boolean is
     (Name'Length > Companion_Suffix'Length
        and then Ada.Strings.Fixed.Tail (Name, Companion_Suffix'Length) =
          Companion_Suffix);

   procedure Adapt_Companion
     (Op : in out Operation.Tree; From : Region_Ptr)
   is
      Sym : constant Sym_Ptr := Type_Symbol
        (Param_Type
           (Lists.Nth_Element (Op.Operation_Inputs, Op.Companion_Param)),
         From);
   begin
      if Sym = null or else not Is_Tagged (Sym)
        or else Sym.Enclosing_Region /= From
        or else
          (Is_Timed_Name (Subtree_Image (Op.Name))
           and then
             (Is_Null (Module_Of (Sym))
              or else not Module.Tree
                (Tree_Ptr_Of (Module_Of (Sym)).all).Is_Interface))
      then
         Op.Name := Id
           (Subtree_Image (Op.Name) & "@Unused", Find_Source_Pos (Op.Name));
      elsif Is_Companion_Name (Subtree_Image (Op.Name)) then
         declare
            Name : constant String := Strings.To_String
              (Identifier.Tree (Tree_Ptr_Of (Op.Name).all).Str);
         begin
            Companion_Names.Include
              (Name (Name'First .. Name'Last - Companion_Suffix'Length));
         end;
      end if;
      Op.Companion_Param := 0;
   end Adapt_Companion;

   function Object_Or_Designated_Type
     (Name : Optional_Tree; From : Region_Ptr) return Sym_Ptr is
   --  Return the type of the object Name, or that of the object that it
   --  designates
      Result : constant Sym_Ptr := Declared_Type (Extended_Type (Name, From));
   begin
      if Result = null then
         return Declared_Type (Designated_By_Object (Name, From));
      elsif Designated_Type (Result) /= null then
         return Declared_Type (Designated_Type (Result));
      else
         return Result;
      end if;
   end Object_Or_Designated_Type;

   function Primitive_Named
     (Name : String; Its_Type : Sym_Ptr; Index : Positive; Count : Natural;
      Key : Optional_Tree := Null_Optional_Tree; Depth : Natural := 0)
      return Sym_Ptr is
   --  Return an operation Name of Its_Type or of one of its ancestors that has
   --  at least Count parameters, where the one at Index, or with the name
   --  Key, is of that type.  Return null if there is none.
      Op_Sym, Result : Sym_Ptr;
   begin
      if Its_Type = null or else Its_Type.Enclosing_Region = null
        or else Depth > Max_Chain
      then
         return null;
      end if;
      Op_Sym := Lookup_In_Region
        (Its_Type.Enclosing_Region, Strings.String_Lookup (Name));
      while Op_Sym /= null loop
         if Is_For (Op_Sym, Its_Type) then
            declare
               Inputs : constant Lists.List := Operation.Tree
                 (Tree_Ptr_Of (Op_Sym.Definition).all).Operation_Inputs;
            begin
               if Lists.Length (Inputs) >= Count then
                  for I in 1 .. Lists.Length (Inputs) loop
                     if (if Is_Null (Key) then I = Index
                         else Subtree_Image (Key) = Subtree_Image
                           (Param_Decl.Tree (Tree_Ptr_Of
                              (Lists.Nth_Element (Inputs, I)).all).Name))
                       and then Type_Symbol
                         (Param_Type (Lists.Nth_Element (Inputs, I)),
                          Op_Sym.Enclosing_Region) = Its_Type
                     then
                        return Op_Sym;
                     end if;
                  end loop;
               end if;
            end;
         end if;
         Op_Sym := Next_Homonym_In_Region (Op_Sym);
      end loop;
      Result := Primitive_Named
        (Name, Declared_Type (Record_Parent (Its_Type)), Index, Count, Key,
         Depth + 1);
      for I in 1 .. Num_Progenitors (Its_Type) loop
         exit when Result /= null;
         Result := Primitive_Named
           (Name, Progenitor (Its_Type, I), Index, Count, Key, Depth + 1);
      end loop;
      return Result;
   end Primitive_Named;

   function Task_Number_Call
     (Object : Optional_Tree; From : Region_Ptr) return Optional_Tree is
     (if Concurrent_Component
        (Object_Or_Designated_Type (Object, From), "Handle@") /= null
        or else Primitive_Named
          (Task_Number_Name, Object_Or_Designated_Type (Object, From), 1, 1) =
            null
      then Null_Optional_Tree
      else Call
        (Selection.Make
           (Prefix => Object,
            Selector => Id (Task_Number_Name, Find_Source_Pos (Object))),
         Lists.Empty_List, Find_Source_Pos (Object)));

   function Has_No_Number
     (Object : Optional_Tree; From : Region_Ptr) return Boolean
   is
      Next : Sym_Ptr := Object_Or_Designated_Type (Object, From);
   begin
      if Next = null then
         return False;
      end if;
      for I in 1 .. Max_Chain loop
         exit when Next = null;
         if Concurrent_Component (Next, "Id@") /= null then
            return False;
         end if;
         Next := Declared_Type (Record_Parent (Next));
      end loop;
      return True;
   end Has_No_Number;

   function Simple_Name (Name : Optional_Tree) return Optional_Tree is
   --  Return the last identifier of Name
     (if Is_Null (Name) then Name
      elsif Tree_Ptr_Of (Name).all in Selection.Tree
      then Selection.Tree (Tree_Ptr_Of (Name).all).Selector
      elsif Tree_Ptr_Of (Name).all in Qualified_Name.Tree
      then Qualified_Name.Tree (Tree_Ptr_Of (Name).all).Id
      else Name);

   procedure Set_Simple_Name
     (Name : in out Optional_Tree; New_Id : Optional_Tree) is
   begin
      if Tree_Ptr_Of (Name).all in Selection.Tree then
         Selection.Tree (Tree_Ptr_Of (Name).all).Selector := New_Id;
      elsif Tree_Ptr_Of (Name).all in Qualified_Name.Tree then
         Qualified_Name.Tree (Tree_Ptr_Of (Name).all).Id := New_Id;
      else
         Name := New_Id;
      end if;
   end Set_Simple_Name;

   procedure Resolve_Timed_Call
     (Call : in out Invocation.Tree; From : Region_Ptr;
      Is_Renamed : out Boolean)
   is
      Prefix : constant String := "Op@";
      Suffix : constant String := "@Select";
      Count : constant Natural := Lists.Length (Call.Operands);
      Last : constant Optional_Tree :=
        (if Count = 0 then Null_Optional_Tree
         else Lists.Nth_Element (Call.Operands, Count));
      Name : Optional_Tree := Call.Prefix;
      Operands : Lists.List;

      function Has_Timed_Operation (Timed_Name : String) return Boolean is
      begin
         if Tree_Ptr_Of (Name).all in Selection.Tree
           and then Primitive_Named
             (Timed_Name, Object_Or_Designated_Type
                (Selection.Tree (Tree_Ptr_Of (Name).all).Prefix, From), 1,
              Lists.Length (Operands) + 1) /= null
         then
            return True;
         end if;
         --  The first parameter of the operation is the controlling one
         for I in 1 .. Lists.Length (Operands) loop
            declare
               Operand : constant Optional_Tree :=
                 Lists.Nth_Element (Operands, I);
               Is_Named : constant Boolean := Not_Null (Operand)
                 and then Tree_Ptr_Of (Operand).all in Reference.Tree;
               Actual : constant Optional_Tree :=
                 (if Is_Named
                  then Reference.Tree (Tree_Ptr_Of (Operand).all).Referent
                  else Operand);
            begin
               exit when not Is_Named and then I > 1;
               if Not_Null (Actual)
                 and then Primitive_Named
                   (Timed_Name, Declared_Type (Extended_Type (Actual, From)),
                    1, Lists.Length (Operands),
                    (if Is_Named
                     then Reference.Tree (Tree_Ptr_Of (Operand).all).Key
                     else Null_Optional_Tree)) /= null
               then
                  return True;
               end if;
            end;
         end loop;
         return False;
      end Has_Timed_Operation;
   begin
      Is_Renamed := False;
      if Is_Null (Last) or else Tree_Ptr_Of (Last).all not in Reference.Tree
        or else Subtree_Image
          (Reference.Tree (Tree_Ptr_Of (Last).all).Key) /= "Wait@"
      then
         return;
      end if;
      while Tree_Ptr_Of (Name).all in Invocation.Tree loop
         Name := Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix;
      end loop;
      declare
         Str : constant String := Subtree_Image (Simple_Name (Name));
      begin
         if Ada.Strings.Fixed.Head (Str, Prefix'Length) = Prefix then
            if Is_Direct_Entry_Call (Name, From) then
               return;
            end if;
            Set_Simple_Name
              (Name, Id
                 (Str (Str'First + Prefix'Length .. Str'Last - Suffix'Length),
                  Find_Source_Pos (Simple_Name (Name))));
         elsif Is_Timed_Name (Str) or else Str (Str'First) = '!'
           or else Ada.Strings.Fixed.Tail (Str, Suffix'Length) = Suffix
         then
            return;
            --  Seen already.  The name can be a reference to the symbol by now
            --  (see Reference_To).
         end if;
      end;
      for I in 1 .. Count - 1 loop
         Lists.Append (Operands, Lists.Nth_Element (Call.Operands, I));
      end loop;
      if Tree_Ptr_Of (Call.Prefix).all not in Invocation.Tree then
         Make_Access_Call (Name, Operands, From);
         declare
            Timed_Name : constant String :=
              Subtree_Image (Simple_Name (Name)) & Timed_Suffix;
         begin
            if Has_Timed_Operation (Timed_Name) then
               Set_Simple_Name
                 (Name, Id (Timed_Name, Find_Source_Pos (Simple_Name (Name))));
               Lists.Append (Operands, Last);
            else
               Is_Renamed := True;
            end if;
         end;
         Call.Prefix := Name;
      else
         Is_Renamed := True;
      end if;
      Call.Operands := Operands;
   end Resolve_Timed_Call;

   procedure Resolve_Requeue
     (Call : in out Invocation.Tree; From : Region_Ptr)
   is
      Prefix : constant String := "Requeue@";
   begin
      if Is_Null (Call.Prefix)
        or else Tree_Ptr_Of (Call.Prefix).all not in Selection.Tree
        or else Tree_Ptr_Of (Selection.Tree
          (Tree_Ptr_Of (Call.Prefix).all).Selector).all not in Identifier.Tree
      then
         return;
      end if;
      declare
         Sel : Selection.Tree renames
           Selection.Tree (Tree_Ptr_Of (Call.Prefix).all);
         Str : constant String := Subtree_Image (Sel.Selector);
      begin
         if Ada.Strings.Fixed.Head (Str, Prefix'Length) /= Prefix
           or else Is_Direct_Entry_Call (Call.Prefix, From)
         then
            return;
         elsif Object_Or_Designated_Type (Sel.Prefix, From) = null then
            return;
         end if;
         declare
            Name : constant String :=
              Str (Str'First + Prefix'Length .. Str'Last);
         begin
            Sel.Selector :=
              Id (Name & Requeue_Suffix, Find_Source_Pos (Sel.Selector));
         end;
      end;
   end Resolve_Requeue;

   procedure Make_Access_Call
     (Name : in out Optional_Tree; Operands : in out Lists.List;
      From : Region_Ptr)
   is
      function Is_In_Companion return Boolean is
      --  The call in the body of the companion itself must not change
         Region : Region_Ptr := From;
      begin
         while Region /= null loop
            if Region.Associated_Symbol /= null
              and then Is_Companion_Name (Sym_Name (Region.Associated_Symbol))
            then
               return True;
            end if;
            Region := Region.Enclosing_Region;
         end loop;
         return False;
      end Is_In_Companion;

      function Object_Of (Actual : Optional_Tree) return Optional_Tree is
      --  Return the object that is designated by Actual
        (if Tree_Ptr_Of (Actual).all in Invocation.Tree
           and then Not_Null
             (Invocation.Tree (Tree_Ptr_Of (Actual).all).Prefix)
           and then Subtree_Image (Invocation.Tree
             (Tree_Ptr_Of (Actual).all).Prefix) = """access_to"""
         then Lists.Nth_Element
           (Invocation.Tree (Tree_Ptr_Of (Actual).all).Operands, 1)
         else Call
           (Id ("""deref""", Find_Source_Pos (Actual)),
            Lists.Make ((1 => Actual)), Find_Source_Pos (Actual)));

      Count : constant Natural := Lists.Length (Operands);

      function Is_Incomplete_At (Sym : Sym_Ptr; Pos : Position)
        return Boolean is
      --  Return True if the full declaration of the type follows Pos.  Such a
      --  call cannot dispatch, RM 3.10.1 (10).
        (Sym /= null and then Sym.Enclosing_Region = From
         and then Strings."=" (Sym.Source_Pos.File, Pos.File)
         and then Source_Positions.">" (Sym.Source_Pos.Line, Pos.Line));

      function Has_Enough (Companion : Sym_Ptr) return Boolean is
      --  Return True if there is such a companion, and the call does not use
      --  the default expression of a controlling access parameter.  The
      --  companion has no default expression for these.
         Num_Needed : Natural := 0;
      begin
         if Companion = null then
            return False;
         end if;
         declare
            Inputs : Lists.List renames Operation.Tree
              (Tree_Ptr_Of (Companion.Definition).all).Operation_Inputs;
         begin
            for I in 1 .. Lists.Length (Inputs) loop
               if Is_Null (Param_Decl.Tree (Tree_Ptr_Of
                 (Lists.Nth_Element (Inputs, I)).all).Param_Default)
               then
                  Num_Needed := Num_Needed + 1;
               end if;
            end loop;
         end;
         return Num_Needed <= Count;
      end Has_Enough;

      Last : Optional_Tree;
      Found : Boolean := False;
      New_Operands : Lists.List;
   begin
      if Is_Null (Name) then
         return;
      end if;
      Last :=
        (if Tree_Ptr_Of (Name).all in Selection.Tree
         then Selection.Tree (Tree_Ptr_Of (Name).all).Selector
         elsif Tree_Ptr_Of (Name).all in Qualified_Name.Tree
         then Qualified_Name.Tree (Tree_Ptr_Of (Name).all).Id
         else Name);
      if Is_Null (Last) or else Tree_Ptr_Of (Last).all not in Identifier.Tree
        or else (for some C of Subtree_Image (Last) => C in '@' | '"')
      then
         return;
      end if;
      declare
         Op_Name : constant String := Strings.To_String
           (Identifier.Tree (Tree_Ptr_Of (Last).all).Str);
         New_Name : constant Optional_Tree :=
           Id (Op_Name & Companion_Suffix, Find_Source_Pos (Last));
         Obj_Type : Sym_Ptr;
      begin
         if not Companion_Names.Contains (Op_Name)
           or else Is_In_Companion
         then
            return;
         end if;
         for I in 1 .. Count loop
            declare
               Operand : constant Optional_Tree :=
                 Lists.Nth_Element (Operands, I);
               Key, Actual, Object, New_Operand : Optional_Tree;
            begin
               Actual := Operand;
               if Not_Null (Operand)
                 and then Tree_Ptr_Of (Operand).all in Reference.Tree
               then
                  Key := Reference.Tree (Tree_Ptr_Of (Operand).all).Key;
                  Actual :=
                    Reference.Tree (Tree_Ptr_Of (Operand).all).Referent;
               end if;
               New_Operand := Operand;
               if Not_Null (Actual) then
                  Object := Object_Of (Actual);
                  if not Is_Incomplete_At
                    (Declared_Type (Extended_Type (Object, From)),
                     Find_Source_Pos (Actual))
                    and then Has_Enough
                      (Primitive_Named
                         (Op_Name & Companion_Suffix,
                          Declared_Type (Extended_Type (Object, From)), I,
                          Count, Key))
                  then
                     Found := True;
                     New_Operand :=
                       (if Is_Null (Key) then Object
                        else Reference.Make (Key => Key, Referent => Object));
                  end if;
               end if;
               Lists.Append (New_Operands, New_Operand);
            end;
         end loop;
         if not Found and then Tree_Ptr_Of (Name).all in Selection.Tree then
            --  X.P (...), where X is the object or designates it
            declare
               Prefix : Optional_Tree renames
                 Selection.Tree (Tree_Ptr_Of (Name).all).Prefix;
            begin
               if Tree_Ptr_Of (Prefix).all in Property.Tree
                 and then Ada.Characters.Handling.To_Lower (Subtree_Image
                   (Property.Tree (Tree_Ptr_Of (Prefix).all).Property_Id)) in
                     "@access" | "@unchecked_access"
               then
                  --  X'Access.P is the same as X.P
                  Prefix := Property.Tree (Tree_Ptr_Of (Prefix).all).Operand;
               elsif Tree_Ptr_Of (Prefix).all in Invocation.Tree
                 and then Not_Null
                   (Invocation.Tree (Tree_Ptr_Of (Prefix).all).Prefix)
                 and then Subtree_Image (Invocation.Tree
                   (Tree_Ptr_Of (Prefix).all).Prefix) = """access_to"""
               then
                  Prefix := Object_Of (Prefix);
               end if;
               Obj_Type := Object_Or_Designated_Type (Prefix, From);
               Found := Obj_Type /= null
                 and then Component (Obj_Type, Last) = null
                 and then Is_Null (Concurrent_Call
                   (Unresolved_Copy (Name), Lists.Empty_List, From,
                    Find_Source_Pos (Name)))
                 and then Primitive_Named
                   (Op_Name & Companion_Suffix, Obj_Type, 1, Count + 1) /=
                     null;
            end;
         end if;
         if not Found then
            return;
         elsif Tree_Ptr_Of (Name).all in Selection.Tree then
            Selection.Tree (Tree_Ptr_Of (Name).all).Selector := New_Name;
         elsif Tree_Ptr_Of (Name).all in Qualified_Name.Tree then
            Qualified_Name.Tree (Tree_Ptr_Of (Name).all).Id := New_Name;
         else
            Name := New_Name;
         end if;
         Operands := New_Operands;
      end;
   end Make_Access_Call;

   procedure Adapt_Implementation
     (Op : in out Operation.Tree; From : Region_Ptr)
   is
      Str : constant Strings.U_String :=
        Identifier.Tree (Tree_Ptr_Of (Op.Name).all).Str;
      Pos : constant Position := Find_Source_Pos (Op.Name);
      First_Param : constant Optional_Tree :=
        Lists.Nth_Element (Op.Operation_Inputs, 1);
      Unit_Mark : constant Optional_Tree := Param_Type (First_Param);
      Unit_Type : constant Sym_Ptr := Type_Symbol (Unit_Mark, From);

      function Kind_Of_Access (Mark : Optional_Tree) return String is
      --  Return the name of the module for an anonymous access type, or ""
         Def : constant Optional_Tree :=
           (if Is_Null (Mark) then Mark else Qualifier.Unqualified_Tree (Mark));
      begin
         if Designated_By (Def, From) = null
           and then
             (Is_Null (Def)
              or else Tree_Ptr_Of (Def).all not in Qualified_Name.Tree
              or else Tree_Ptr_Of (Qualified_Name.Tree
                (Tree_Ptr_Of (Def).all).Prefix).all not in Invocation.Tree)
         then
            return "";
         end if;
         return Subtree_Image (Invocation.Tree (Tree_Ptr_Of
           (Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Prefix).all).Prefix);
      end Kind_Of_Access;

      function Conforms
        (Old_Mark, New_Mark : Optional_Tree; Old_From : Region_Ptr;
         Ancestor : Sym_Ptr) return Boolean is
      --  Return True if the types are the same, where Unit_Type takes the
      --  place of Ancestor
         Is_Access : constant Boolean := Kind_Of_Access (New_Mark) /= "";
         Old_Type : constant Sym_Ptr := Declared_Type
           (if Is_Access then Designated_By (Old_Mark, Old_From)
            else Type_Symbol (Old_Mark, Old_From));
         New_Type : constant Sym_Ptr := Declared_Type
           (if Is_Access then Designated_By (New_Mark, From)
            else Type_Symbol (New_Mark, From));
      begin
         if Kind_Of_Access (Old_Mark) /= Kind_Of_Access (New_Mark) then
            return False;
         elsif Old_Type = null and then New_Type = null then
            --  Perhaps T'Class or an access-to-subprogram type
            return Ada.Characters.Handling.To_Lower
              (Subtree_Image (Old_Mark)) =
                Ada.Characters.Handling.To_Lower (Subtree_Image (New_Mark));
         end if;
         return Old_Type = New_Type
           or else (Old_Type = Ancestor and then New_Type = Unit_Type);
      end Conforms;

      type Form_List is
        array (1 .. Operation.Max_Implementations) of Strings.U_String;
      Forms : Form_List;
      Num_Forms : Natural := 0;
      --  The kinds of first parameters seen

      procedure Add_Form (Form : Strings.U_String) is
      begin
         if Num_Forms < Forms'Last
           and then (for all I in 1 .. Num_Forms =>
                       Strings."/=" (Forms (I), Form))
         then
            Num_Forms := Num_Forms + 1;
            Forms (Num_Forms) := Form;
         end if;
      end Add_Form;

      Found : Optional_Tree;
      --  The subprogram that Op implements

      procedure Visit_Ancestors (Sym : Sym_Ptr; Depth : Natural);

      procedure Visit (Ancestor : Sym_Ptr; Depth : Natural) is
      --  Look at the operations of Ancestor and of its ancestors
         Old_Sym : Sym_Ptr;
      begin
         if Ancestor = null or else Ancestor.Enclosing_Region = null
           or else Depth > Max_Chain
         then
            return;
         end if;
         Old_Sym := Lookup_In_Region (Ancestor.Enclosing_Region, Str);
         while Old_Sym /= null and then Is_Null (Found) loop
            if Old_Sym.Kind = Operation_Sym_Kind
              and then Not_Null (Old_Sym.Definition)
              and then Tree_Ptr_Of (Old_Sym.Definition).all in Operation.Tree
            then
               declare
                  Old : Operation.Tree renames
                    Operation.Tree (Tree_Ptr_Of (Old_Sym.Definition).all);
                  Count : constant Natural :=
                    Lists.Length (Old.Operation_Inputs);
                  First : constant Optional_Tree :=
                    (if Count = 0 then Null_Optional_Tree
                     else Param_Type
                       (Lists.Nth_Element (Old.Operation_Inputs, 1)));
                  Region : constant Region_Ptr := Old_Sym.Enclosing_Region;
                  Is_Access : constant Boolean :=
                    Not_Null (First) and then Kind_Of_Access (First) /= "";
               begin
                  if Count = Lists.Length (Op.Operation_Inputs)
                    and then Lists.Length (Old.Operation_Outputs) =
                      Lists.Length (Op.Operation_Outputs)
                    and then Declared_Type
                      (if Is_Access then Designated_By (First, Region)
                       else Type_Symbol (First, Region)) = Ancestor
                    and then
                      (for all I in 2 .. Count => Conforms
                         (Param_Type
                            (Lists.Nth_Element (Old.Operation_Inputs, I)),
                          Param_Type
                            (Lists.Nth_Element (Op.Operation_Inputs, I)),
                          Region, Ancestor))
                    and then
                      (Lists.Is_Empty (Old.Operation_Outputs)
                       or else Conforms
                         (Param_Type
                            (Lists.Nth_Element (Old.Operation_Outputs, 1)),
                          Param_Type
                            (Lists.Nth_Element (Op.Operation_Outputs, 1)),
                          Region, Ancestor))
                  then
                     Add_Form (Strings.String_Lookup
                       (Kind_Of_Access (First) & " "
                        & Param_Decl.Param_Kind'Image
                          (Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                             (Old.Operation_Inputs, 1)).all).Kind)));
                     if Num_Forms = Op.Implementation then
                        Found := Old_Sym.Definition;
                     end if;
                  end if;
               end;
            end if;
            Old_Sym := Next_Homonym_In_Region (Old_Sym);
         end loop;
         Visit_Ancestors (Ancestor, Depth + 1);
      end Visit;

      procedure Visit_Ancestors (Sym : Sym_Ptr; Depth : Natural) is
      begin
         Visit (Declared_Type (Record_Parent (Sym)), Depth);
         for I in 1 .. Num_Progenitors (Sym) loop
            exit when Not_Null (Found);
            Visit (Progenitor (Sym, I), Depth);
         end loop;
      end Visit_Ancestors;

      function Its_Call return Optional_Tree is
        (if Tree_Ptr_Of (Op.Statements).all in Control_Stmt.Tree
         then Control_Stmt.Tree (Tree_Ptr_Of (Op.Statements).all).Values
         else Op.Statements);
   begin
      Op.Is_Implementation := True;
      if Unit_Type /= null then
         Visit_Ancestors (Unit_Type, 0);
      end if;
      if Is_Null (Found) then
         Op.Name := Id
           (Unit_Name (Unit_Type) & "@Unused@" & Strings.To_String (Str)
            & Ada.Strings.Fixed.Trim
                (Natural'Image (Op.Implementation), Ada.Strings.Left), Pos);
         Op.Implementation := 0;
         return;
      end if;
      declare
         Old : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Found).all);
         Actuals : Lists.List;
      begin
         for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
            declare
               Old_Param : Param_Decl.Tree renames Param_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element
                    (Old.Operation_Inputs, I)).all);
               Param : Param_Decl.Tree renames Param_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element
                    (Op.Operation_Inputs, I)).all);
               Actual : Optional_Tree;
            begin
               Param.Name := Unresolved_Copy (Old_Param.Name);
               Actual := Unresolved_Copy (Old_Param.Name);
               if I = 1 then
                  Param.Kind := Old_Param.Kind;
                  if Kind_Of_Access (Old_Param.Param_Type) /= "" then
                     Param.Param_Type := Unresolved_Copy
                       (Qualifier.Unqualified_Tree (Old_Param.Param_Type));
                     declare
                        Module_Name : Invocation.Tree renames Invocation.Tree
                          (Tree_Ptr_Of (Qualified_Name.Tree (Tree_Ptr_Of
                             (Param.Param_Type).all).Prefix).all);
                     begin
                        Module_Name.Operands :=
                          Lists.Make ((1 => Copy_Tree (Unit_Mark)));
                     end;
                     Actual := Call
                       (Id ("""deref""", Pos), Lists.Make ((1 => Actual)),
                        Pos);
                  end if;
               end if;
               Lists.Append (Actuals, Actual);
            end;
         end loop;
         Invocation.Tree (Tree_Ptr_Of (Its_Call).all).Operands := Actuals;
      end;
      Op.Implementation := 0;
   end Adapt_Implementation;

   function Class_Expression
     (Old : Sym_Ptr; Is_Post : Boolean) return Optional_Tree is
   --  Return the expression given for the aspect Pre'Class or Post'Class of
   --  the operation Old, with what is added for stable properties, or a null
   --  tree
      Aspects : constant Lists.List :=
        Operation.Tree (Tree_Ptr_Of (Old.Definition).all).Aspects;
      Stable  : constant Optional_Tree :=
        (if Is_Post and then Ada_Aspects.Has_Stable_Properties
         then Stable_Properties.Class_Wide_Test (Old)
         else Null_Optional_Tree);
   begin
      for I in 1 .. Lists.Length (Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
         begin
            if Subtree_Image (Aspect.Key) =
              (if Is_Post then "Post@Class" else "Pre@Class")
            then
               return
                 (if Is_Null (Stable) then Aspect.Referent
                  elsif Is_Null (Aspect.Referent) then Stable
                  else Binary.Make
                    (Operator => Binary.And_Then_Op,
                     Left_Operand => Aspect.Referent,
                     Right_Operand => Stable,
                     Source_Pos => Find_Source_Pos (Aspect.Referent)));
            end if;
         end;
      end loop;
      return Stable;
   end Class_Expression;

   function For_Descendant
     (Expr : Optional_Tree; Old : Sym_Ptr; Op : Operation.Tree;
      Op_Region : Region_Ptr) return Optional_Tree
   is
   --  Return a copy of Expr, which belongs to a class-wide aspect of Old, for
   --  Op, which overrides Old.  The names of the parameters become those of
   --  Op.  Primitive functions of the type of Old keep their names, and are
   --  found by the types of the parameters of Op.  Other names denote the
   --  same as in Expr.
      Old_Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Old.Definition).all);
      Pos : constant Position := Find_Source_Pos (Expr);

      function Name_Of (Params : Lists.List; I : Positive)
        return Optional_Tree is
        (if Tree_Ptr_Of (Lists.Nth_Element (Params, I)).all in Param_Decl.Tree
         then Param_Decl.Tree
           (Tree_Ptr_Of (Lists.Nth_Element (Params, I)).all).Name
         else Null_Optional_Tree);

      function Is_Primitive (Func : Sym_Ptr) return Boolean is
      --  Return True if Func is a primitive operation of a type that is
      --  declared next to Old and is the type of a parameter of Old
         function Has_Type (List : Lists.List; Its_Type : Sym_Ptr)
           return Boolean is
           (for some I in 1 .. Lists.Length (List) =>
              Not_Null (Param_Type (Lists.Nth_Element (List, I)))
              and then Is_Null (Class_Mark
                (Param_Type (Lists.Nth_Element (List, I))))
              and then
                (Type_Symbol
                   (Param_Type (Lists.Nth_Element (List, I)),
                    Func.Enclosing_Region) = Its_Type
                 or else Designated_By
                   (Param_Type (Lists.Nth_Element (List, I)),
                    Func.Enclosing_Region) = Its_Type));
         Its_Type : Sym_Ptr;
      begin
         if Func.Enclosing_Region.Syms /= Old.Enclosing_Region.Syms
           or else Is_Null (Func.Definition)
           or else Tree_Ptr_Of (Func.Definition).all not in Operation.Tree
         then
            return False;
         end if;
         for I in 1 .. Lists.Length (Old_Op.Operation_Inputs) loop
            Its_Type := Type_Symbol
              (Param_Type (Lists.Nth_Element (Old_Op.Operation_Inputs, I)),
               Old.Enclosing_Region);
            if Its_Type /= null
              and then Its_Type.Enclosing_Region.Syms =
                Old.Enclosing_Region.Syms
              and then
                (Has_Type
                   (Operation.Tree
                      (Tree_Ptr_Of (Func.Definition).all).Operation_Inputs,
                    Its_Type)
                 or else Has_Type
                   (Operation.Tree
                      (Tree_Ptr_Of (Func.Definition).all).Operation_Outputs,
                    Its_Type))
            then
               return True;
            end if;
         end loop;
         return False;
      end Is_Primitive;

      function New_Name (Name : Strings.U_String) return Strings.U_String is
         use type Strings.U_String_Index;
         Sym, Next : Sym_Ptr;
      begin
         for I in 1 .. Lists.Length (Old_Op.Operation_Inputs) loop
            if Subtree_Image (Name_Of (Old_Op.Operation_Inputs, I)) =
              Strings.To_String (Name)
            then
               return Identifier.Tree
                 (Tree_Ptr_Of (Name_Of (Op.Operation_Inputs, I)).all).Str;
            end if;
         end loop;
         Sym := Name_Symbol
           (Identifier.Make (Name, Pos), Old.Enclosing_Region);
         if Sym = null then
            return Name;
         end if;
         Next := Sym;
         while Next /= null loop
            if Next = Old
              or else (Next.Kind = Operation_Sym_Kind
                       and then Is_Primitive (Next))
            then
               return Name;
            end if;
            Next := Next_Homonym_In_Region (Next);
         end loop;
         return Identifier.Tree
           (Tree_Ptr_Of (Reference_To (Sym, Op_Region, Pos)).all).Str;
      end New_Name;

      Was_In_Contract : constant Boolean := In_Contract;
      Result : Optional_Tree;
   begin
      In_Contract := True;
      Result := Instances.Renamed_Copy
        (Expr, New_Name'Unrestricted_Access);
      In_Contract := Was_In_Contract;
      return Result;
   end For_Descendant;

   function Old_With_Tag
     (Operand : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree
   is
      Param : constant Sym_Ptr :=
        (if Tree_Ptr_Of (Operand).all in Identifier.Tree
         then Name_Symbol (Operand, From) else null);
      Its_Type : Sym_Ptr;
   begin
      if Param = null or else Is_Null (Param.Definition)
        or else Tree_Ptr_Of (Param.Definition).all not in Param_Decl.Tree
        or else Not_Null (Class_Mark (Param_Type (Param.Definition)))
      then
         return Null_Optional_Tree;
      end if;
      Its_Type := Declared_Type (Symbol_Type (Param));
      if Its_Type = null
        or else not Has_Module (Its_Type, Must_Be_Tagged => True)
      then
         return Null_Optional_Tree;
      end if;
      return Call
        (Reference_To (Its_Type, From, Pos),
         Lists.Make
           ((1 => Property.Make
               (Operand => Call
                  (Qualifier.Qualify
                     (Qualifiers =>
                        (Qualifier.Is_Polymorphic => True, others => False),
                      Operand => Reference_To (Its_Type, From, Pos)),
                   Lists.Make ((1 => Unresolved_Copy (Operand))), Pos),
                Property_Id => Id ("@Old", Pos),
                Source_Pos => Pos))),
         Pos);
   end Old_With_Tag;

   function Can_Have_Class_Contract (Op : Operation.Tree) return Boolean is
      Op_Sym : Sym_Ptr;
      Other : Sym_Ptr;
   begin
      if Op.Sem_Info = null or else Is_Null (Op.Name)
        or else Tree_Ptr_Of (Op.Name).all not in Identifier.Tree
        or else Op.Is_Abstract or else Op.Is_Import
        or else Not_Null (Op.Op_Equiv)
        or else Lists.Is_Empty (Op.Operation_Inputs)
      then
         return False;
      elsif (for some C of Subtree_Image (Op.Name) => C = '@') then
         return Ada.Strings.Fixed.Index
           (Subtree_Image (Op.Name), "@Checked") > 0;
      elsif Op.Place in Visible_Part | Private_Part or else not Op.Is_Def then
         --  An expression function in the private part can complete a
         --  declaration, whose contracts would be replaced
         return not Op.Is_Def or else not Is_Completion (Op);
      end if;
      Op_Sym := Sem_Ptr (Op.Sem_Info).Associated_Symbol;
      if Op_Sym = null then
         return False;
      end if;
      Other := Lookup_In_Region (Op_Sym.Enclosing_Region, Op_Sym.Str);
      while Other /= null loop
         if Other /= Op_Sym and then Other.Kind = Operation_Sym_Kind
           and then Not_Null (Other.Definition)
           and then Tree_Ptr_Of (Other.Definition).all in Operation.Tree
           and then not Operation.Tree
             (Tree_Ptr_Of (Other.Definition).all).Is_Def
           and then Lists.Length (Operation.Tree
             (Tree_Ptr_Of (Other.Definition).all).Operation_Inputs) =
               Lists.Length (Op.Operation_Inputs)
         then
            return False;
         end if;
         Other := Next_Homonym_In_Region (Other);
      end loop;
      return True;
   end Can_Have_Class_Contract;

   function Is_Completion (Op : Operation.Tree) return Boolean is
      Op_Sym : constant Sym_Ptr :=
        (if Op.Sem_Info = null then null
         else Sem_Ptr (Op.Sem_Info).Associated_Symbol);
      Other : Sym_Ptr;

      function Same_Types (Left, Right : Lists.List) return Boolean is
        (Lists.Length (Left) = Lists.Length (Right)
         and then (for all I in 1 .. Lists.Length (Left) =>
           Ada.Characters.Handling.To_Lower
             (Subtree_Image (Param_Type (Lists.Nth_Element (Left, I)))) =
           Ada.Characters.Handling.To_Lower
             (Subtree_Image (Param_Type (Lists.Nth_Element (Right, I))))));
   begin
      if not Op.Is_Def or else Op_Sym = null then
         return False;
      end if;
      Other := Lookup_In_Region (Op_Sym.Enclosing_Region, Op_Sym.Str);
      while Other /= null loop
         if Other /= Op_Sym and then Other.Kind = Operation_Sym_Kind
           and then Not_Null (Other.Definition)
           and then Tree_Ptr_Of (Other.Definition).all in Operation.Tree
           and then not Operation.Tree
             (Tree_Ptr_Of (Other.Definition).all).Is_Def
           and then Same_Types
             (Operation.Tree
                (Tree_Ptr_Of (Other.Definition).all).Operation_Inputs,
              Op.Operation_Inputs)
         then
            return True;
         end if;
         Other := Next_Homonym_In_Region (Other);
      end loop;
      return False;
   end Is_Completion;

   Checked_Suffix : constant String := "@Checked";

   function Original_Of (Checked : Sym_Ptr) return Sym_Ptr is
   --  Return the symbol of S if Checked is that of S@Checked
      Name : constant String := Sym_Name (Checked);
      Pos : constant Position := Checked.Source_Pos;
      Result : Sym_Ptr := Lookup_In_Region
        (Checked.Enclosing_Region, Strings.String_Lookup
           (Name (Name'First .. Name'Last - Checked_Suffix'Length)));
   begin
      while Result /= null loop
         exit when Result.Kind = Operation_Sym_Kind
           and then Source_Positions."=" (Result.Source_Pos, Pos);
         Result := Next_Homonym_In_Region (Result);
      end loop;
      return Result;
   end Original_Of;

   function Is_In_Checked_Operation (Region : Region_Ptr) return Boolean is
      Next : Region_Ptr := Region;
   begin
      while Next /= null and then Next.Associated_Symbol /= null loop
         if Ends_With (Next.Associated_Symbol, Checked_Suffix) then
            return True;
         end if;
         Next := Next.Enclosing_Region;
      end loop;
      return False;
   end Is_In_Checked_Operation;

   function Num_Inputs (Op_Sym : Sym_Ptr) return Natural is
     (Lists.Length (Operation.Tree
        (Tree_Ptr_Of (Op_Sym.Definition).all).Operation_Inputs));

   function Checked_Operation
     (Its_Type : Sym_Ptr; Name : Optional_Tree; Num_Args : Natural;
      From : Region_Ptr) return Optional_Tree
   is
      Simple : constant Optional_Tree :=
        (if Tree_Ptr_Of (Name).all in Selection.Tree
         then Selection.Tree (Tree_Ptr_Of (Name).all).Selector else Name);
      Checked : constant Strings.U_String :=
        Strings.String_Lookup (Subtree_Image (Simple) & Checked_Suffix);

      function Search (Sym : Sym_Ptr; Depth : Natural) return Sym_Ptr is
         Result : Sym_Ptr;
         Mod_Tree : Optional_Tree;
      begin
         if Sym = null or else Sym.Enclosing_Region = null
           or else Depth > 20
         then
            return null;
         end if;
         Result := Lookup_In_Region (Sym.Enclosing_Region, Checked);
         while Result /= null loop
            if Result.Kind = Operation_Sym_Kind
              and then Num_Inputs (Result) >= Num_Args
              and then
                (for some I in 1 .. Num_Inputs (Result) =>
                   Declared_Type (Type_Symbol
                     (Class_Mark (Param_Type (Lists.Nth_Element
                        (Operation.Tree (Tree_Ptr_Of
                           (Result.Definition).all).Operation_Inputs, I))),
                      Result.Enclosing_Region)) = Sym)
            then
               return Result;
            end if;
            Result := Next_Homonym_In_Region (Result);
         end loop;
         Result := Search
           (Declared_Type (Record_Parent (Sym)), Depth + 1);
         Mod_Tree := Module_Of (Sym);
         if Result = null and then Not_Null (Mod_Tree) then
            declare
               Progenitors : constant Lists.List := Module.Tree
                 (Tree_Ptr_Of (Mod_Tree).all).Implements_Interfaces;
               Item : Optional_Tree;
            begin
               for I in 1 .. Lists.Length (Progenitors) loop
                  Item := Lists.Nth_Element (Progenitors, I);
                  Result := Search
                    (Declared_Type (Type_Symbol
                       ((if Tree_Ptr_Of (Item).all in Param_Decl.Tree
                         then Param_Type (Item) else Item),
                        Sym.Enclosing_Region)), Depth + 1);
                  exit when Result /= null;
               end loop;
            end;
         end if;
         return Result;
      end Search;

      Found : Sym_Ptr;
   begin
      if Tree_Ptr_Of (Simple).all not in Identifier.Tree then
         return Null_Optional_Tree;
      end if;
      Found := Search (Declared_Type (Its_Type), 0);
      return
        (if Found = null then Null_Optional_Tree
         else Reference_To (Found, From, Find_Source_Pos (Name)));
   end Checked_Operation;

   procedure Find_Class_Contracts
     (Op_Sym : Sym_Ptr; Is_Post : Boolean; Sources : out Sym_List;
      Has_True : out Boolean) is
   --  Return the operations whose aspect Pre'Class or Post'Class applies to
   --  Op_Sym.  Has_True is set if the expression True applies as well, since
   --  the aspect is not given for an operation that Op_Sym overrides, nor for
   --  those which that one overrides; RM 6.1.1 (18).
      Result : Sym_List;
      Is_Trivial : Boolean := False;

      function Is_Given (Sym : Sym_Ptr) return Boolean is
         Found : Boolean := Not_Null (Class_Expression (Sym, Is_Post));
         procedure Check (Old : Sym_Ptr) is
         begin
            Found := Found or else Not_Null (Class_Expression (Old, Is_Post));
         end Check;
      begin
         if not Found then
            Visit_Overridden (Sym, Check'Access);
         end if;
         return Found;
      end Is_Given;

      procedure Add (Sym : Sym_Ptr) is
         Expr : constant Optional_Tree := Class_Expression (Sym, Is_Post);
      begin
         if Not_Null (Expr) then
            if not Result.Contains (Sym) then
               Result.Append (Sym);
            end if;
            Is_Trivial := Is_Trivial
              or else Ada.Characters.Handling.To_Lower (Subtree_Image (Expr))
                in "true" | "#true";
         elsif not Is_Given (Sym) then
            Is_Trivial := True;
         end if;
      end Add;
   begin
      Add (Op_Sym);
      Visit_Overridden (Op_Sym, Add'Access);
      Sources := Result;
      Has_True := Is_Trivial;
   end Find_Class_Contracts;

   procedure Dispatch_To_Abstract
     (Expr : Optional_Tree; Op : Operation.Tree; Op_Sym : Sym_Ptr) is
   --  Expr is a copy of a class-wide precondition or postcondition for Op.
   --  If it calls an abstract function of a type T with a parameter P of Op,
   --  then change P to T'Class (P).  This happens for an operation of an
   --  abstract type that is not abstract itself, which can only be called for
   --  objects of descendants.
      Has_Abstract : Boolean := False;

      function Abstract_Type_Of (Name : Optional_Tree) return Sym_Ptr is
      --  If Name is a parameter of an abstract type, then return the type
         Sym : Sym_Ptr;
         Mod_Tree : Optional_Tree;
      begin
         if Is_Null (Name) or else Tree_Ptr_Of (Name).all not in Identifier.Tree
         then
            return null;
         end if;
         for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
            declare
               Param : constant Optional_Tree :=
                 Lists.Nth_Element (Op.Operation_Inputs, I);
            begin
               if Tree_Ptr_Of (Param).all in Param_Decl.Tree
                 and then Subtree_Image
                   (Param_Decl.Tree (Tree_Ptr_Of (Param).all).Name) =
                     Subtree_Image (Name)
                 and then Is_Null (Class_Mark (Param_Type (Param)))
               then
                  Sym := Declared_Type
                    (Type_Symbol (Param_Type (Param),
                     Op_Sym.Enclosing_Region));
                  if Sym /= null and then Is_Tagged (Sym) then
                     Mod_Tree := Module_Of (Sym);
                     if Not_Null (Mod_Tree)
                       and then Module.Tree
                         (Tree_Ptr_Of (Mod_Tree).all).Is_Abstract
                     then
                        return Sym;
                     end if;
                  end if;
                  return null;
               end if;
            end;
         end loop;
         return null;
      end Abstract_Type_Of;

      function Function_Of
        (Its_Type : Sym_Ptr; Name : Optional_Tree; Num_Args : Natural;
         Depth : Natural := 0) return Sym_Ptr is
      --  Return the function Name of Its_Type or the nearest ancestor that is
      --  called, preferring one that is not abstract
         Result : Sym_Ptr;
         Other  : Sym_Ptr;
      begin
         if Its_Type = null or else Its_Type.Enclosing_Region = null
           or else Depth > 20
         then
            return null;
         end if;
         Result := Lookup_In_Region
           (Its_Type.Enclosing_Region,
            Identifier.Tree (Tree_Ptr_Of (Name).all).Str);
         while Result /= null loop
            if Is_For (Result, Its_Type)
              and then Num_Inputs (Result) >= Num_Args
            then
               return Result;
            end if;
            Result := Next_Homonym_In_Region (Result);
         end loop;
         Result := Function_Of
           (Declared_Type (Record_Parent (Its_Type)), Name, Num_Args,
            Depth + 1);
         for I in 1 .. Num_Progenitors (Its_Type) loop
            exit when Result /= null and then not Operation.Tree
              (Tree_Ptr_Of (Result.Definition).all).Is_Abstract;
            Other := Function_Of
              (Declared_Type (Progenitor (Its_Type, I)), Name, Num_Args,
               Depth + 1);
            if Other /= null then
               Result := Other;
            end if;
         end loop;
         return Result;
      end Function_Of;

      function Dispatching
        (Operand, Name : Optional_Tree; Num_Args : Natural)
         return Optional_Tree is
      --  Return Operand, an argument in a call of Name, with a conversion if
      --  the function is abstract
         Its_Type : constant Sym_Ptr := Abstract_Type_Of (Operand);
         Func : constant Sym_Ptr :=
           (if Its_Type = null then null
            else Function_Of (Its_Type, Name, Num_Args));
         Pos : constant Position := Find_Source_Pos (Name);
      begin
         if Func = null or else not Operation.Tree
           (Tree_Ptr_Of (Func.Definition).all).Is_Abstract
         then
            return Operand;
         end if;
         return Call
           (Qualifier.Qualify
              (Qualifiers =>
                 (Qualifier.Is_Polymorphic => True, others => False),
               Operand => Reference_To
                 (Its_Type, Op_Sym.Enclosing_Region, Pos)),
            Lists.Make ((1 => Operand)), Pos);
      end Dispatching;

      procedure Change (OT : Optional_Tree) is
      begin
         if Is_Null (OT) then
            return;
         end if;
         for I in 1 .. Num_Operands (Tree_Ptr_Of (OT).all) loop
            Change (Nth_Operand (Tree_Ptr_Of (OT).all, I));
         end loop;
         if Tree_Ptr_Of (OT).all in Selection.Tree then
            --  P.F
            declare
               T : Selection.Tree renames
                 Selection.Tree (Tree_Ptr_Of (OT).all);
            begin
               if Tree_Ptr_Of (T.Selector).all in Identifier.Tree then
                  T.Prefix := Dispatching (T.Prefix, T.Selector, 1);
               end if;
            end;
            return;
         end if;
         if Tree_Ptr_Of (OT).all not in Invocation.Tree then
            return;
         end if;
         declare
            T : Invocation.Tree renames
              Invocation.Tree (Tree_Ptr_Of (OT).all);
            New_Operands : Lists.List;
         begin
            if Is_Null (T.Prefix)
              or else Tree_Ptr_Of (T.Prefix).all not in Identifier.Tree
            then
               return;
            end if;
            for I in 1 .. Lists.Length (T.Operands) loop
               Lists.Append
                 (New_Operands, Dispatching
                    (Lists.Nth_Element (T.Operands, I), T.Prefix,
                     Lists.Length (T.Operands)));
            end loop;
            T.Operands := New_Operands;
         end;
      end Change;
   begin
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         if Tree_Ptr_Of (Lists.Nth_Element (Op.Operation_Inputs, I)).all in
           Param_Decl.Tree
         then
            Has_Abstract := Has_Abstract or else Abstract_Type_Of
              (Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                 (Op.Operation_Inputs, I)).all).Name) /= null;
         end if;
      end loop;
      if Has_Abstract then
         Change (Expr);
      end if;
   end Dispatch_To_Abstract;

   function Class_Contract
     (Op : Operation.Tree; Op_Region : Region_Ptr; Is_Post : Boolean)
      return Optional_Tree
   is
      Op_Sym : Sym_Ptr :=
        (if Op.Sem_Info = null then null
         else Sem_Ptr (Op.Sem_Info).Associated_Symbol);
      Result : Optional_Tree;
      Seen, Sources : Sym_List;
      Has_True : Boolean;

      procedure Add (Test : Optional_Tree) is
      begin
         if Is_Null (Result) then
            Result := Test;
         elsif Is_Post then
            Result := Binary.Make
              (Binary.And_Then_Op, Test, Result,
               Source_Pos => Find_Source_Pos (Test));
         else
            Result := Binary.Make
              (Binary.Or_Else_Op, Test, Result,
               Source_Pos => Find_Source_Pos (Test));
         end if;
      end Add;

      procedure Add_Inherited (Old : Sym_Ptr) is
         Expr : Optional_Tree;
      begin
         if not Seen.Contains (Old) then
            Seen.Append (Old);
            Expr := Class_Expression (Old, Is_Post);
            if Not_Null (Expr) then
               Add (For_Descendant (Expr, Old, Op, Op_Region));
            end if;
         end if;
      end Add_Inherited;
   begin
      if Op_Sym /= null and then Ends_With (Op_Sym, Checked_Suffix) then
         if Is_Post then
            return Null_Optional_Tree;
         end if;
         --  Use the precondition of S for S@Checked
         Op_Sym := Original_Of (Op_Sym);
      end if;
      if Op_Sym = null then
         return Null_Optional_Tree;
      end if;
      if not Is_Post then
         Find_Class_Contracts (Op_Sym, Is_Post, Sources, Has_True);
         if Has_True then
            --  A precondition holds if one of the expressions is True
            return Null_Optional_Tree;
         end if;
      end if;
      Result := Class_Expression (Op_Sym, Is_Post);
      if Not_Null (Result) then
         Result := Instances.Deep_Copy (Result);
      end if;
      Visit_Overridden (Op_Sym, Add_Inherited'Access);
      Dispatch_To_Abstract (Result, Op, Op_Sym);
      return Result;
   end Class_Contract;

   function Class_Wide_Operation
     (Object, Selector : Optional_Tree; From : Region_Ptr)
      return Optional_Tree
   is
      Next, Op_Sym : Sym_Ptr;
      Result : Sym_Ptr := null;
      Pos : constant Position := Find_Source_Pos (Selector);
   begin
      if Tree_Ptr_Of (Selector).all not in Identifier.Tree then
         return Null_Optional_Tree;
      end if;
      Next := Extended_Type (Object, From);
      if Next = null then
         Next := Designated_By_Object (Object, From);
      elsif Designated_Type (Next) /= null then
         Next := Designated_Type (Next);
      end if;
      Next := Declared_Type (Next);
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Op_Sym := Lookup_In_Region
           (Next.Enclosing_Region,
            Identifier.Tree (Tree_Ptr_Of (Selector).all).Str);
         while Op_Sym /= null loop
            if Op_Sym.Kind = Operation_Sym_Kind
              and then Not_Null (Op_Sym.Definition)
              and then Tree_Ptr_Of (Op_Sym.Definition).all in Operation.Tree
            then
               declare
                  Inputs : constant Lists.List := Operation.Tree
                    (Tree_Ptr_Of (Op_Sym.Definition).all).Operation_Inputs;
                  Mark : constant Optional_Tree :=
                    (if Lists.Is_Empty (Inputs) then Null_Optional_Tree
                     else Class_Mark
                       (Param_Type (Lists.Nth_Element (Inputs, 1))));
               begin
                  if Not_Null (Mark)
                    and then Declared_Type
                      (Type_Symbol (Mark, Op_Sym.Enclosing_Region)) = Next
                  then
                     if Result /= null
                       --  The body has a symbol of its own
                       and then Operation.Tree
                         (Tree_Ptr_Of (Op_Sym.Definition).all).Is_Def =
                           Operation.Tree
                             (Tree_Ptr_Of (Result.Definition).all).Is_Def
                     then
                        --  Overloaded
                        return Null_Optional_Tree;
                     end if;
                     if Result = null
                       or else not Operation.Tree
                         (Tree_Ptr_Of (Op_Sym.Definition).all).Is_Def
                     then
                        Result := Op_Sym;
                     end if;
                  elsif Is_For (Op_Sym, Next) then
                     --  A primitive operation
                     return Null_Optional_Tree;
                  end if;
               end;
            end if;
            Op_Sym := Next_Homonym_In_Region (Op_Sym);
         end loop;
         if Result /= null then
            return Reference_To (Result, From, Pos);
         end if;
         Next := Declared_Type (Record_Parent (Next));
      end loop;
      return Null_Optional_Tree;
   end Class_Wide_Operation;

   procedure Add_Late_Error (Place : Optional_Tree; Message : String) is
   begin
      Late_Errors.Append
        ((Place, Strings.String_Lookup (Message), Is_Place => False));
   end Add_Late_Error;

   procedure Report_Late_Errors is
   begin
      for Next of Late_Errors loop
         if Next.Is_Place
           or else Subtree_Image (Next.Tree) in "Pre@Class" | "Post@Class"
         then
            --  For the second one: the name of an aspect, which the user has
            --  not written like that
            Sem_Error (Strings.To_String (Next.Text),
                       Src_Pos => Find_Source_Pos (Next.Tree));
         else
            Sem_Error (Next.Tree, Strings.To_String (Next.Text));
         end if;
      end loop;
      Late_Errors.Clear;
   end Report_Late_Errors;

   procedure Check_Inherited_Private
     (Decls : Lists.List; From : Region_Ptr)
   is
      function Sees_Private_Part (Pkg : Region_Ptr) return Boolean is
      --  Return True if the visible part of the package of From is within the
      --  package Pkg, at a point where the private part of Pkg is visible
         Next : Region_Ptr := From;
         Result : Boolean := False;
         Unit : Optional_Tree;
      begin
         for I in 1 .. Max_Chain loop
            exit when Next = null;
            if Next = Pkg
              or else (Next.Syms /= null and then Next.Syms = Pkg.Syms)
            then
               return Result;
            end if;
            Unit := Package_Tree (Next);
            Result := Result
              or else Is_Null (Unit)
              or else Tree_Ptr_Of (Unit).Place = Private_Part
              or else Module.Tree (Tree_Ptr_Of (Unit).all).Is_Private_Child
              or else
                (Tree_Ptr_Of (Unit).Place = Elsewhere
                 and then Tree_Ptr_Of (Module.Tree
                   (Tree_Ptr_Of (Unit).all).Name).all in Identifier.Tree);
            --  The last one is in the body of a package
            Next := Next.Enclosing_Region;
         end loop;
         return False;
      end Sees_Private_Part;

      function Overrides_Visible (Op_Sym : Sym_Ptr) return Boolean is
         Result : Boolean := False;

         procedure Check (Old : Sym_Ptr) is
         begin
            Result := Result
              or else Tree_Ptr_Of (Old.Definition).Place = Visible_Part;
         end Check;
      begin
         Visit_Overridden (Op_Sym, Check'Access);
         return Result;
      end Overrides_Visible;

      function Completes_Visible (Op_Sym, Its_Type : Sym_Ptr) return Boolean is
      --  Return True if Op_Sym is an expression function that completes a
      --  function in the visible part
         Other : Sym_Ptr :=
           Lookup_In_Region (Op_Sym.Enclosing_Region, Op_Sym.Str);
      begin
         if Operation.Tree (Tree_Ptr_Of (Op_Sym.Definition).all).Is_Def then
            while Other /= null loop
               if Other /= Op_Sym and then Is_For (Other, Its_Type)
                 and then not Operation.Tree
                   (Tree_Ptr_Of (Other.Definition).all).Is_Def
                 and then Tree_Ptr_Of (Other.Definition).Place = Visible_Part
                 and then Lists.Length (Operation.Tree
                   (Tree_Ptr_Of (Other.Definition).all).Operation_Inputs) =
                     Lists.Length (Operation.Tree
                       (Tree_Ptr_Of (Op_Sym.Definition).all).Operation_Inputs)
               then
                  return True;
               end if;
               Other := Next_Homonym_In_Region (Other);
            end loop;
         end if;
         return False;
      end Completes_Visible;

      procedure Check_Extension (Its_Type : Sym_Ptr) is
         Ancestor : Sym_Ptr := Declared_Type (Record_Parent (Its_Type));

         function Is_Overridden (Op_Sym : Sym_Ptr) return Boolean is
         --  Return True if Its_Type or a type between it and Ancestor has
         --  such an operation
            Next : Sym_Ptr := Its_Type;
            Other : Sym_Ptr;
         begin
            while Next /= null and then Next /= Ancestor loop
               Other := Lookup_In_Region (Next.Enclosing_Region, Op_Sym.Str);
               while Other /= null loop
                  if Is_For (Other, Next)
                    and then Lists.Length (Operation.Tree
                      (Tree_Ptr_Of (Other.Definition).all).Operation_Inputs) =
                        Lists.Length (Operation.Tree
                          (Tree_Ptr_Of (Op_Sym.Definition).all)
                             .Operation_Inputs)
                  then
                     return True;
                  end if;
                  Other := Next_Homonym_In_Region (Other);
               end loop;
               Next := Declared_Type (Record_Parent (Next));
            end loop;
            return False;
         end Is_Overridden;
      begin
         for I in 1 .. Max_Chain loop
            exit when Ancestor = null or else Ancestor.Enclosing_Region = null;
            if Sees_Private_Part (Ancestor.Enclosing_Region)
              and then not Class_Invariant_Owners
                (Ancestor, Only_Checked => False).Is_Empty
            then
               for J in 1 .. Num_Symbols_In_Region (Ancestor.Enclosing_Region)
               loop
                  declare
                     Op_Sym : constant Sym_Ptr :=
                       Nth_Symbol_In_Region (Ancestor.Enclosing_Region, J);
                  begin
                     if Op_Sym.Kind = Operation_Sym_Kind
                       and then Not_Null (Op_Sym.Definition)
                       and then Tree_Ptr_Of (Op_Sym.Definition).Place =
                         Private_Part
                       and then (for all C of Sym_Name (Op_Sym) => C /= '@')
                       and then Is_For (Op_Sym, Ancestor)
                       and then not Operation.Tree
                         (Tree_Ptr_Of (Op_Sym.Definition).all).Is_Abstract
                       and then not Is_Overridden (Op_Sym)
                       and then not Overrides_Visible (Op_Sym)
                       and then not Completes_Visible (Op_Sym, Ancestor)
                     then
                        Late_Errors.Append
                          ((Its_Type.Definition, Strings.String_Lookup
                             ("The private operation " & Sym_Name (Op_Sym)
                              & " of " & Sym_Name (Ancestor)
                              & " must be overridden, since a "
                              & "Type_Invariant'Class applies to "
                              & Sym_Name (Ancestor)),
                            Is_Place => False));
                     end if;
                  end;
               end loop;
            end if;
            Ancestor := Declared_Type (Record_Parent (Ancestor));
         end loop;
      end Check_Extension;
   begin
      if not PSC.Ada_Aspects.Has_Invariants then
         return;
      end if;
      for I in 1 .. Lists.Length (Decls) loop
         declare
            Decl : constant Optional_Tree := Lists.Nth_Element (Decls, I);
            Sym : Sym_Ptr;
         begin
            if Not_Null (Decl) and then Tree_Ptr_Of (Decl).all in Type_Decl.Tree
            then
               Sym := Type_Symbol
                 (Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Name, From);
               if Sym /= null and then Declared_Type (Sym) = Sym
                 and then
                   (Tree_Ptr_Of (Decl).Place = Visible_Part
                    or else Hidden (Sym, "Private_Extension") /= null)
                 and then Record_Parent (Sym) /= null
               then
                  Check_Extension (Sym);
               end if;
            end if;
         end;
      end loop;
   end Check_Inherited_Private;

   procedure Check_Iterator_Views (Decls : Lists.List; From : Region_Ptr) is
      Suffix : constant String := "@Iterator_View";
   begin
      for I in 1 .. Lists.Length (Decls) loop
         if Not_Null (Lists.Nth_Element (Decls, I))
           and then Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all in
             Obj_Decl.Tree
         then
            declare
               Decl : Obj_Decl.Tree renames Obj_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Decls, I)).all);
               Name : constant String := Strings.To_String (Decl.Name.Str);
               Sym : Sym_Ptr;
            begin
               if Ada.Strings.Fixed.Tail (Name, Suffix'Length) = Suffix then
                  Sym := Type_Symbol
                    (Id (Name (Name'First .. Name'Last - Suffix'Length),
                         Source_Positions.Null_Source_Position), From);
                  if Sym /= null and then Iterator_Views.Problem (Sym) /= ""
                  then
                     Late_Errors.Append
                       ((Decl.Obj_Value, Strings.String_Lookup
                          (Iterator_Views.Problem (Sym)), Is_Place => True));
                  end if;
               end if;
            end;
         end if;
      end loop;
   end Check_Iterator_Views;

   procedure Check_Class_Contracts (Decls : Lists.List; From : Region_Ptr) is

      function Place_Of (Tree : Optional_Tree) return Optional_Tree is
      --  Return Tree, or the instantiation if it is within an instance
         Next : Region_Ptr := From;
         Unit : Optional_Tree;
      begin
         for I in 1 .. Max_Chain loop
            exit when Next = null;
            Unit := Package_Tree (Next);
            if Not_Null (Unit)
              and then Not_Null
                (Module.Tree (Tree_Ptr_Of (Unit).all).Instance_Of)
              and then not Module.Tree (Tree_Ptr_Of (Unit).all).Is_Sample
            then
               return Module.Tree (Tree_Ptr_Of (Unit).all).Instance_Of;
            end if;
            Next := Next.Enclosing_Region;
         end loop;
         return Tree;
      end Place_Of;

      function Same_Contracts (Left, Right : Sym_Ptr) return Boolean is
      --  Return True if the same class-wide preconditions apply to both
         Left_List, Right_List : Sym_List;
         Left_True, Right_True : Boolean;
      begin
         Find_Class_Contracts (Left, False, Left_List, Left_True);
         Find_Class_Contracts (Right, False, Right_List, Right_True);
         return Left_True = Right_True
           and then (for all S of Left_List => Right_List.Contains (S))
           and then (for all S of Right_List => Left_List.Contains (S));
      end Same_Contracts;

      procedure Check_Precondition (Op_Sym : Sym_Ptr; Aspect : Optional_Tree)
      is
      --  RM 6.1.1 (17.1/4)
         Overrides, Is_Given : Boolean := False;

         procedure Check (Old : Sym_Ptr) is
         begin
            Overrides := True;
            Is_Given := Is_Given
              or else Not_Null (Class_Expression (Old, Is_Post => False));
         end Check;
      begin
         Visit_Overridden (Op_Sym, Check'Access);
         if Overrides and then not Is_Given then
            Late_Errors.Append
              ((Place_Of (Aspect), Strings.String_Lookup
                 ("Pre'Class has no effect here, since the operation "
                  & "overrides one without a class-wide precondition"),
                Is_Place => False));
         end if;
      end Check_Precondition;

      procedure Check_Renaming 
        (Op_Sym : Sym_Ptr; Op : Operation.Tree; Name : Optional_Tree) is
      --  RM 6.1.1 (17/3)
         Renamed : Sym_Ptr;

         procedure Check (Old : Sym_Ptr) is
         begin
            if Renamed /= null and then not Same_Contracts (Renamed, Old) then
               Late_Errors.Append
                 ((Place_Of (Name), Strings.String_Lookup
                    ("A renaming cannot override an operation if other "
                     & "class-wide preconditions apply to "
                     & Sym_Name (Renamed)), Is_Place => False));
               Renamed := null;
            end if;
         end Check;
      begin
         if Tree_Ptr_Of (Name).all not in Identifier.Tree then
            return;
         end if;
         Renamed := Name_Symbol (Name, From);
         while Renamed /= null loop
            exit when Renamed /= Op_Sym
              and then Renamed.Kind = Operation_Sym_Kind
              and then Not_Null (Renamed.Definition)
              and then Tree_Ptr_Of (Renamed.Definition).all in Operation.Tree
              and then Lists.Length (Operation.Tree
                (Tree_Ptr_Of (Renamed.Definition).all).Operation_Inputs) =
                  Lists.Length (Op.Operation_Inputs)
              and then (for some I in 1 .. Lists.Length (Op.Operation_Inputs)
                =>
                  Is_For (Renamed, Type_Symbol
                    (Param_Type (Lists.Nth_Element (Op.Operation_Inputs, I)),
                     From)));
            Renamed := Next_Homonym_In_Region (Renamed);
         end loop;
         if Renamed /= null then
            Visit_Overridden (Op_Sym, Check'Access);
         end if;
      end Check_Renaming;

      procedure Check_Expression
        (Expr : Optional_Tree; Op_Sym : Sym_Ptr; Op : Operation.Tree) is
      --  Within the expression, the parameters of the tagged type T are of a
      --  notional type derived from T.  It has the primitive operations of T
      --  but not the other ones, RM 6.1.1 (7).

         function Tagged_Type (Mark : Optional_Tree) return Sym_Ptr is
         --  Return the type if it is a tagged type declared next to Op_Sym
            Sym : constant Sym_Ptr :=
              (if Is_Null (Mark) then null
               else Declared_Type (Type_Symbol (Mark, From)));
         begin
            return
              (if Sym = null or else Sym.Enclosing_Region = null
                 or else Sym.Enclosing_Region.Syms /=
                   Op_Sym.Enclosing_Region.Syms
                 or else not Has_Module (Sym, Must_Be_Tagged => True)
               then null else Sym);
         end Tagged_Type;

         function Param_Of (Name : Optional_Tree) return Sym_Ptr is
         --  If Name is that of a parameter of a tagged type, then return the
         --  type
         begin
            if Is_Null (Name)
              or else Tree_Ptr_Of (Name).all not in Identifier.Tree
            then
               return null;
            end if;
            for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
               declare
                  Param : constant Optional_Tree :=
                    Lists.Nth_Element (Op.Operation_Inputs, I);
               begin
                  if Tree_Ptr_Of (Param).all in Param_Decl.Tree
                    and then Subtree_Image
                      (Param_Decl.Tree (Tree_Ptr_Of (Param).all).Name) =
                        Subtree_Image (Name)
                  then
                     return Tagged_Type (Param_Type (Param));
                  end if;
               end;
            end loop;
            return null;
         end Param_Of;

         function Other_Of (Name : Optional_Tree) return Sym_Ptr is
         --  If Name denotes something else that is of a tagged type T or of
         --  T'Class, then return T
            Sym : Sym_Ptr;
            Its_Type : Sym_Ptr;
         begin
            if Is_Null (Name) or else Param_Of (Name) /= null then
               return null;
            elsif Tree_Ptr_Of (Name).all in Selection.Tree
              or else Tree_Ptr_Of (Name).all in Identifier.Tree
            then
               Sym := Name_Symbol (Name, From);
               if Sym /= null and then Sym.Kind = Operation_Sym_Kind
                 and then Sym.Enclosing_Region.Syms /=
                   Op_Sym.Enclosing_Region.Syms
                 and then Not_Null (Sym.Definition)
                 and then Tree_Ptr_Of (Sym.Definition).all in Operation.Tree
                 and then not Lists.Is_Empty (Operation.Tree
                   (Tree_Ptr_Of (Sym.Definition).all).Operation_Outputs)
               then
                  declare
                     Output : constant Optional_Tree := Lists.Nth_Element
                       (Operation.Tree
                          (Tree_Ptr_Of (Sym.Definition).all)
                             .Operation_Outputs, 1);
                     Mark : constant Optional_Tree :=
                       (if Tree_Ptr_Of (Output).all in Param_Decl.Tree
                        then Param_Type (Output) else Output);
                  begin
                     return Tagged_Type
                       (if Not_Null (Mark) and then Not_Null (Class_Mark (Mark))
                        then Class_Mark (Mark) else Mark);
                  end;
               elsif Sym /= null
                 and then Sym.Kind in Operation_Sym_Kind | Type_Sym_Kind
                   | Module_Sym_Kind
               then
                  return null;
               end if;
            elsif Tree_Ptr_Of (Name).all not in Invocation.Tree
              or else Is_Null
                (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix)
              or else Subtree_Image
                (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix) /=
                   """deref"""
            then
               return null;
            end if;
            Its_Type := Declared_Type (Extended_Type (Name, From));
            return
              (if Its_Type = null or else Its_Type.Enclosing_Region = null
                 or else Its_Type.Enclosing_Region.Syms /=
                   Op_Sym.Enclosing_Region.Syms
                 or else not Has_Module (Its_Type, Must_Be_Tagged => True)
               then null else Its_Type);
         end Other_Of;

         procedure Report (Where : Optional_Tree; What : String) is
         begin
            Late_Errors.Append
              ((Place_Of (Where), Strings.String_Lookup
                 (What & " in a class-wide precondition or postcondition, "
                  & "which also applies to descendants of the type"),
                Is_Place => False));
         end Report;

         procedure Check_Call (Call : Invocation.Tree) is
            Func : Sym_Ptr;
            Actual : Optional_Tree;

            function Is_For_Type
              (Its_Type : Sym_Ptr; I : Positive; Is_Primitive : Boolean)
               return Boolean is
            --  Return True if parameter I of Func is of the type or of an
            --  ancestor of it, and whether Func is a primitive operation of
            --  that one is as given by Is_Primitive
               Inputs : constant Lists.List := Operation.Tree
                 (Tree_Ptr_Of (Func.Definition).all).Operation_Inputs;
               Formal, Next : Sym_Ptr;
            begin
               if I > Lists.Length (Inputs)
                 or else Is_Null (Param_Type (Lists.Nth_Element (Inputs, I)))
                 or else Not_Null (Class_Mark
                   (Param_Type (Lists.Nth_Element (Inputs, I))))
               then
                  return False;
               end if;
               Formal := Declared_Type (Type_Symbol
                 (Param_Type (Lists.Nth_Element (Inputs, I)),
                  Func.Enclosing_Region));
               Next := Its_Type;
               for J in 1 .. Max_Chain loop
                  exit when Next = null or else Next = Formal;
                  Next := Declared_Type (Record_Parent (Next));
               end loop;
               return Next /= null and then Next.Enclosing_Region /= null
                 and then
                   (Next.Enclosing_Region.Syms = Func.Enclosing_Region.Syms)
                      = Is_Primitive;
            end Is_For_Type;
         begin
            if Tree_Ptr_Of (Call.Prefix).all not in Identifier.Tree
              and then Tree_Ptr_Of (Call.Prefix).all not in Selection.Tree
            then
               return;
            end if;
            Func := Name_Symbol (Call.Prefix, From);
            if Func = null or else Func.Kind /= Operation_Sym_Kind
              or else Is_Null (Func.Definition)
              or else Tree_Ptr_Of (Func.Definition).all not in Operation.Tree
            then
               return;
            end if;
            for I in 1 .. Lists.Length (Call.Operands) loop
               Actual := Lists.Nth_Element (Call.Operands, I);
               if Param_Of (Actual) /= null
                 and then Is_For_Type
                   (Param_Of (Actual), I, Is_Primitive => False)
               then
                  Report (Call.Prefix, Sym_Name (Func) & " cannot be called "
                          & "with " & Subtree_Image (Actual)
                          & " since it is not a primitive operation,");
                  exit;
               elsif Other_Of (Actual) /= null
                 and then Is_For_Type
                   (Other_Of (Actual), I, Is_Primitive => True)
               then
                  Report (Actual, "Only the parameters can be operands of the "
                          & "primitive operation " & Sym_Name (Func));
                  exit;
               end if;
            end loop;
         end Check_Call;
      begin
         if Is_Null (Expr) then
            return;
         elsif Tree_Ptr_Of (Expr).all in Invocation.Tree then
            declare
               Call : Invocation.Tree renames
                 Invocation.Tree (Tree_Ptr_Of (Expr).all);
            begin
               if Call.Kind in
                 Invocation.Operation_Call | Invocation.General_Invocation
               then
                  Check_Call (Call);
               end if;
               for I in 1 .. Lists.Length (Call.Operands) loop
                  Check_Expression
                    (Lists.Nth_Element (Call.Operands, I), Op_Sym, Op);
               end loop;
            end;
         elsif Tree_Ptr_Of (Expr).all in Binary.Tree then
            declare
               Left : Optional_Tree renames
                 Binary.Tree (Tree_Ptr_Of (Expr).all).Left_Operand;
               Right : Optional_Tree renames
                 Binary.Tree (Tree_Ptr_Of (Expr).all).Right_Operand;
            begin
               if Param_Of (Left) /= null
                 and then Param_Of (Left) = Other_Of (Right)
               then
                  Report (Right, Subtree_Image (Left) & " cannot be combined "
                          & "with another object");
               elsif Param_Of (Right) /= null
                 and then Param_Of (Right) = Other_Of (Left)
               then
                  Report (Left, Subtree_Image (Right) & " cannot be combined "
                          & "with another object");
               end if;
               Check_Expression (Left, Op_Sym, Op);
               Check_Expression (Right, Op_Sym, Op);
            end;
         elsif Tree_Ptr_Of (Expr).all in Unary.Tree then
            Check_Expression
              (Unary.Tree (Tree_Ptr_Of (Expr).all).Operand, Op_Sym, Op);
         end if;
      end Check_Expression;

      procedure Check_Type (Its_Type : Sym_Ptr) is
      --  Report the operations that must be overridden because their
      --  preconditions differ, RM 6.1.1 (10 .. 16)

         function Operation_Of (Sym, Like : Sym_Ptr) return Sym_Ptr is
         --  Return the operation of Sym with the same name and number of
         --  parameters as Like, if any
            Result : Sym_Ptr := Lookup_In_Region
              (Sym.Enclosing_Region, Like.Str);
         begin
            while Result /= null loop
               exit when Is_For (Result, Sym)
                 and then Lists.Length (Operation.Tree
                   (Tree_Ptr_Of (Result.Definition).all).Operation_Inputs) =
                     Lists.Length (Operation.Tree
                       (Tree_Ptr_Of (Like.Definition).all).Operation_Inputs);
               Result := Next_Homonym_In_Region (Result);
            end loop;
            return Result;
         end Operation_Of;

         procedure Check_Operation (P2 : Sym_Ptr) is
            Next : Sym_Ptr := Declared_Type (Record_Parent (Its_Type));
            P1 : Sym_Ptr;
            List_1, List_2 : Sym_List;
            Has_True : Boolean;
         begin
            if Operation_Of (Its_Type, P2) /= null then
               return;
            end if;
            for I in 1 .. Max_Chain loop
               exit when Next = null or else Next.Enclosing_Region = null;
               P1 := Operation_Of (Next, P2);
               exit when P1 /= null;
               Next := Declared_Type (Record_Parent (Next));
            end loop;
            if P1 = null or else Operation.Tree
              (Tree_Ptr_Of (P1.Definition).all).Is_Abstract
            then
               return;
            end if;
            Find_Class_Contracts (P1, False, List_1, Has_True);
            if Has_True then
               return;
            end if;
            Find_Class_Contracts (P2, False, List_2, Has_True);
            if (for some S of List_2 => not List_1.Contains (S)) then
               Late_Errors.Append
                 ((Place_Of (Its_Type.Definition), Strings.String_Lookup
                    ("The operation " & Sym_Name (P2) & " must be overridden, "
                     & "since the parent type and the interface have "
                     & "different class-wide preconditions"),
                Is_Place => False));
            end if;
         end Check_Operation;

         Mod_Tree : constant Optional_Tree := Module_Of (Its_Type);
      begin
         if Is_Null (Mod_Tree)
           or else Module.Tree (Tree_Ptr_Of (Mod_Tree).all).Is_Abstract
           or else Record_Parent (Its_Type) = null
         then
            return;
         end if;
         declare
            Progenitors : constant Lists.List := Module.Tree
              (Tree_Ptr_Of (Mod_Tree).all).Implements_Interfaces;
            Item : Optional_Tree;
            Sym, Op_Sym : Sym_Ptr;
         begin
            for I in 1 .. Lists.Length (Progenitors) loop
               Item := Lists.Nth_Element (Progenitors, I);
               Sym := Declared_Type (Type_Symbol
                 ((if Tree_Ptr_Of (Item).all in Param_Decl.Tree
                   then Param_Type (Item) else Item),
                  Its_Type.Enclosing_Region));
               if Sym /= null and then Sym.Enclosing_Region /= null then
                  for J in 1 .. Num_Symbols_In_Region (Sym.Enclosing_Region)
                  loop
                     Op_Sym := Nth_Symbol_In_Region (Sym.Enclosing_Region, J);
                     if Is_For (Op_Sym, Sym)
                       and then (for all C of Sym_Name (Op_Sym) => C /= '@')
                     then
                        Check_Operation (Op_Sym);
                     end if;
                  end loop;
               end if;
            end loop;
         end;
      end Check_Type;
   begin
      if not PSC.Ada_Aspects.Has_Class_Contracts then
         return;
      end if;
      for I in 1 .. Lists.Length (Decls) loop
         declare
            Decl : constant Optional_Tree := Lists.Nth_Element (Decls, I);
            Sym : Sym_Ptr;
         begin
            if Is_Null (Decl) then
               null;
            elsif Tree_Ptr_Of (Decl).all in Operation.Tree then
               declare
                  Op : Operation.Tree renames
                    Operation.Tree (Tree_Ptr_Of (Decl).all);
               begin
                  Sym :=
                    (if Op.Sem_Info = null then null
                     else Sem_Ptr (Op.Sem_Info).Associated_Symbol);
                  if Sym = null
                    or else (for some C of Subtree_Image (Op.Name) => C = '@')
                  then
                     null;
                  elsif Not_Null (Op.Op_Equiv) then
                     Check_Renaming (Sym, Op, Op.Op_Equiv);
                  elsif Op.Is_Renaming_As_Body then
                     Check_Renaming
                       (Sym, Op, Invocation.Tree (Tree_Ptr_Of
                          (if Lists.Is_Empty (Op.Operation_Outputs)
                           then Op.Statements
                           else Lists.Nth_Element (Invocation.Tree
                             (Tree_Ptr_Of (Op.Statements).all).Operands, 1))
                                .all).Prefix);
                  else
                     for J in 1 .. Lists.Length (Op.Aspects) loop
                        declare
                           Aspect : Reference.Tree renames Reference.Tree
                             (Tree_Ptr_Of
                                (Lists.Nth_Element (Op.Aspects, J)).all);
                           Key : constant String := Subtree_Image (Aspect.Key);
                        begin
                           if Key = "Pre@Class" then
                              Check_Precondition (Sym, Aspect.Key);
                           end if;
                           if Key in "Pre@Class" | "Post@Class" then
                              Check_Expression (Aspect.Referent, Sym, Op);
                           end if;
                        end;
                     end loop;
                  end if;
               end;
            elsif Tree_Ptr_Of (Decl).all in Type_Decl.Tree then
               Sym := Type_Symbol
                 (Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Name, From);
               if Sym /= null and then Declared_Type (Sym) = Sym then
                  Check_Type (Sym);
               end if;
            end if;
         end;
      end loop;
   end Check_Class_Contracts;

   function Inherited_Interface_Operations
     (Decls : Lists.List; From : Region_Ptr; Types : out Lists.List)
      return Lists.List
   is
      Result : Lists.List;

      function Conform
        (Old, New_Op : Operation.Tree; Old_From : Region_Ptr;
         Old_Type, New_Type : Sym_Ptr) return Boolean is
      --  Return True if New_Op, which is about to be declared in From for
      --  New_Type, has the parameters and result of Old, for Old_Type.
      --  Types that are not known are assumed to be the same.
         function Same_Type (Left, Right : Sym_Ptr) return Boolean is
           (Left = null or else Right = null
            or else Declared_Type (Left) = Declared_Type (Right)
            or else (Left = Old_Type and then Right = New_Type));
         function Same_Types (Old_List, New_List : Lists.List) return Boolean
         is
           (Lists.Length (Old_List) = Lists.Length (New_List)
            and then
              (for all I in 1 .. Lists.Length (Old_List) =>
                 Same_Type
                   (Type_Symbol
                      (Param_Type (Lists.Nth_Element (Old_List, I)), Old_From),
                    Type_Symbol
                      (Param_Type (Lists.Nth_Element (New_List, I)), From))));
      begin
         return Same_Types (Old.Operation_Inputs, New_Op.Operation_Inputs)
           and then
             Same_Types (Old.Operation_Outputs, New_Op.Operation_Outputs);
      end Conform;

      function Is_Declared (Its_Type : Sym_Ptr; New_Op : Operation.Tree)
         return Boolean is
      --  Return True if there is such an operation of Its_Type or of one of
      --  its ancestors
         Name : constant Strings.U_String :=
           Identifier.Tree (Tree_Ptr_Of (New_Op.Name).all).Str;
         Next : Sym_Ptr := Its_Type;
         Op_Sym : Sym_Ptr;
      begin
         for I in 1 .. Max_Chain loop
            exit when Next = null or else Next.Enclosing_Region = null;
            Op_Sym := Lookup_In_Region (Next.Enclosing_Region, Name);
            while Op_Sym /= null loop
               if Is_For (Op_Sym, Next)
                 and then Conform
                   (Operation.Tree (Tree_Ptr_Of (Op_Sym.Definition).all),
                    New_Op, Op_Sym.Enclosing_Region, Next, Its_Type)
               then
                  return True;
               end if;
               Op_Sym := Next_Homonym_In_Region (Op_Sym);
            end loop;
            Next := Declared_Type (Record_Parent (Next));
         end loop;
         return False;
      end Is_Declared;

      procedure Relocate
        (Params : Lists.List; Interface_Sym, Its_Type : Sym_Ptr) is
      --  Replace the names of the types of Params, which are visible where
      --  the interface is declared, with names that are visible in From.
      --  Replace the interface with Its_Type.
      begin
         for I in 1 .. Lists.Length (Params) loop
            declare
               Param : Trees.Tree'Class renames
                 Tree_Ptr_Of (Lists.Nth_Element (Params, I)).all;

               procedure Replace (Mark : in out Optional_Tree) is
                  Sym : Sym_Ptr;
               begin
                  if Is_Null (Mark) then
                     return;
                  elsif Tree_Ptr_Of (Mark).all in Qualifier.Tree then
                     Replace (Qualifier.Tree (Tree_Ptr_Of (Mark).all).Operand);
                     return;
                  elsif Tree_Ptr_Of (Mark).all in Operation.Tree then
                     Relocate
                       (Operation.Tree
                          (Tree_Ptr_Of (Mark).all).Operation_Inputs,
                        Interface_Sym, Its_Type);
                     Relocate
                       (Operation.Tree
                          (Tree_Ptr_Of (Mark).all).Operation_Outputs,
                        Interface_Sym, Its_Type);
                     return;
                  end if;
                  Sym := Type_Symbol (Mark, Interface_Sym.Enclosing_Region);
                  if Sym = Interface_Sym then
                     Mark := Identifier.Make
                       (Its_Type.Str, Find_Source_Pos (Mark));
                  elsif Sym /= null then
                     Mark := Reference_To
                       (Sym, From, Find_Source_Pos (Mark));
                  end if;
               end Replace;
            begin
               if Param in Param_Decl.Tree then
                  Replace (Param_Decl.Tree (Param).Param_Type);
               end if;
            end;
         end loop;
      end Relocate;

      procedure Add_From (Interface_Sym, Its_Type : Sym_Ptr) is
      --  Add the null procedures and, if it is abstract, the abstract
      --  subprograms that Its_Type inherits from the interface
         Next : Sym_Ptr;

         function Is_Same (Prior, New_Op : Operation.Tree) return Boolean is
         --  Return True if Prior, from another progenitor of the same type,
         --  is the same as New_Op
           (Strings."="
              (Identifier.Tree (Tree_Ptr_Of (Prior.Name).all).Str,
               Identifier.Tree (Tree_Ptr_Of (New_Op.Name).all).Str)
            and then Conform (Prior, New_Op, From, Its_Type, Its_Type));

         Is_Abstract_Type : constant Boolean :=
           Not_Null (Module_Of (Its_Type))
             and then
               (Module.Tree (Tree_Ptr_Of (Module_Of (Its_Type)).all)
                  .Is_Abstract
                or else Module.Tree
                  (Tree_Ptr_Of (Module_Of (Its_Type)).all).Is_Interface);

         function Is_Null_Body (Statements : Optional_Tree) return Boolean is
         --  Return True for the body of a null procedure, which might start
         --  with checks of its parameters
           (if Tree_Ptr_Of (Statements).all in Binary.Tree
            then Binary."="
              (Binary.Tree (Tree_Ptr_Of (Statements).all).Operator,
               Binary.Then_Stmt_Op)
              and then Is_Null_Body
                (Binary.Tree (Tree_Ptr_Of (Statements).all).Right_Operand)
            else Tree_Ptr_Of (Statements).all in Control_Stmt.Tree
              and then Control_Stmt."="
                (Control_Stmt.Tree (Tree_Ptr_Of (Statements).all).Kind,
                 Control_Stmt.Null_Stmt));

         procedure Add_Op (Op : Operation.Tree) is
            New_Op : Optional_Tree;
            Is_Timed : constant Boolean := Not_Null (Op.Name)
              and then Is_Timed_Name (Subtree_Image (Op.Name));
         begin
            if Is_Null (Op.Name)
              or else Tree_Ptr_Of (Op.Name).all not in Identifier.Tree
              or else
                (if Op.Is_Abstract then not Is_Abstract_Type
                 else not Op.Is_Def or else Is_Null (Op.Statements)
                   or else
                     (not Is_Null_Body (Op.Statements)
                      and then not Is_Timed))
            then
               return;
            end if;
            New_Op := Instances.Copy_Unanalyzed (Optional (Op));
            declare
               New_Tree : Operation.Tree renames
                 Operation.Tree (Tree_Ptr_Of (New_Op).all);
            begin
               Relocate (New_Tree.Operation_Inputs, Interface_Sym, Its_Type);
               Relocate (New_Tree.Operation_Outputs, Interface_Sym, Its_Type);
               if Is_Declared (Its_Type, New_Tree)
                 or else
                   (for some I in 1 .. Lists.Length (Result) =>
                      Is_Same (Operation.Tree (Tree_Ptr_Of
                        (Lists.Nth_Element (Result, I)).all), New_Tree))
               then
                  return;
               end if;
               if Is_Timed
                 and then not Is_Requeue_Name (Subtree_Image (Op.Name))
               then
                  --  The first actual is Interface'Class (X)
                  Qualifier.Tree (Tree_Ptr_Of (Invocation.Tree (Tree_Ptr_Of
                    (Lists.Nth_Element (Invocation.Tree (Tree_Ptr_Of
                       (New_Tree.Statements).all).Operands, 1)).all)
                         .Prefix).all).Operand :=
                    Identifier.Make
                      (Its_Type.Str, Find_Source_Pos (New_Tree.Name));
               end if;
            end;
            Lists.Append (Result, New_Op);
         end Add_Op;
      begin
         if Interface_Sym = null
           or else Interface_Sym.Enclosing_Region = null
           or else Interface_Sym.Enclosing_Region.Associated_Symbol = null
         then
            return;
         end if;
         --  The operations are declared next to it
         Next := null;
         for Index in 1 .. Num_Symbols_In_Region
           (Interface_Sym.Enclosing_Region)
         loop
            Next := Nth_Symbol_In_Region
              (Interface_Sym.Enclosing_Region, Index);
            if Next /= null and then Is_For (Next, Interface_Sym) then
               Add_Op (Operation.Tree (Tree_Ptr_Of (Next.Definition).all));
            end if;
         end loop;
      end Add_From;

      procedure Add_All
        (Mod_Tree : Optional_Tree; Region : Region_Ptr; Its_Type : Sym_Ptr;
         Depth : Natural) is
      --  Add those from all of the progenitors in Mod_Tree
      begin
         if Is_Null (Mod_Tree) or else Depth > 20 then
            return;
         end if;
         declare
            Progenitors : constant Lists.List := Module.Tree
              (Tree_Ptr_Of (Mod_Tree).all).Implements_Interfaces;
         begin
            for I in 1 .. Lists.Length (Progenitors) loop
               declare
                  Item : constant Optional_Tree :=
                    Lists.Nth_Element (Progenitors, I);
                  Sym : constant Sym_Ptr := Declared_Type (Type_Symbol
                    ((if Tree_Ptr_Of (Item).all in Param_Decl.Tree
                      then Param_Type (Item) else Item), Region));
               begin
                  Add_From (Sym, Its_Type);
                  if Sym /= null then
                     --  The first progenitor of an interface is its parent
                     declare
                        Parent : Sym_Ptr :=
                          Declared_Type (Record_Parent (Sym));
                     begin
                        for J in 1 .. Max_Chain loop
                           exit when Parent = null;
                           Add_From (Parent, Its_Type);
                           Add_All
                             (Module_Of (Parent), Parent.Enclosing_Region,
                              Its_Type, Depth + 1);
                           Parent := Declared_Type (Record_Parent (Parent));
                        end loop;
                     end;
                     Add_All
                       (Module_Of (Sym), Sym.Enclosing_Region, Its_Type,
                        Depth + 1);
                  end if;
               end;
            end loop;
         end;
      end Add_All;
   begin
      Types := Lists.Empty_List;
      for I in 1 .. Lists.Length (Decls) loop
         declare
            Decl : constant Optional_Tree := Lists.Nth_Element (Decls, I);
            Sym : Sym_Ptr;
         begin
            if Not_Null (Decl) and then Tree_Ptr_Of (Decl).all in Type_Decl.Tree
            then
               Sym := Type_Symbol
                 (Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Name, From);
               if Sym /= null then
                  Add_All (Module_Of (Sym), From, Sym, 0);
                  while Lists.Length (Types) < Lists.Length (Result) loop
                     Lists.Append (Types, Decl);
                  end loop;
               end if;
            end if;
         end;
      end loop;
      return Result;
   end Inherited_Interface_Operations;

   procedure Insert_After
     (Types, New_Decls : Lists.List; Decls : in out Lists.List)
   is
      Result : Lists.List;
   begin
      if Lists.Is_Empty (New_Decls) then
         return;
      end if;
      for I in 1 .. Lists.Length (Decls) loop
         declare
            Decl : constant Optional_Tree := Lists.Nth_Element (Decls, I);
         begin
            Lists.Append (Result, Decl);
            for J in 1 .. Lists.Length (New_Decls) loop
               if Tree_Ptr_Of (Lists.Nth_Element (Types, J)) =
                 Tree_Ptr_Of (Decl)
               then
                  Lists.Append (Result, Lists.Nth_Element (New_Decls, J));
               end if;
            end loop;
         end;
      end loop;
      Decls := Result;
   end Insert_After;

   procedure Insert_After
     (Types, New_Decls : Lists.List; Sequence : in out Optional_Tree)
   is
      Group : Lists.List;
   begin
      if Lists.Is_Empty (New_Decls) or else Is_Null (Sequence) then
         return;
      elsif Tree_Ptr_Of (Sequence).all in Binary.Tree then
         declare
            T : Binary.Tree renames
              Binary.Tree (Tree_Ptr_Of (Sequence).all);
         begin
            Insert_After (Types, New_Decls, T.Left_Operand);
            Insert_After (Types, New_Decls, T.Right_Operand);
         end;
         return;
      end if;
      Lists.Append (Group, Sequence);
      Insert_After (Types, New_Decls, Group);
      if Lists.Length (Group) > 1 then
         Sequence := Instances.Sequence (Group);
      end if;
   end Insert_After;

   -----------------------
   -- Static predicates --
   -----------------------

   Everything : constant Value_Set := Value_Ranges.To_Vector
     ((Low => Static_Integer'First / 2, High => Static_Integer'Last / 2), 1);

   function Inside_Parentheses (Expr : Optional_Tree) return Optional_Tree is
   --  Return Expr without its parentheses.  In contrast to
   --  Invocation.Remove_Parentheses, return T'(X) as it is.
     (if Not_Null (Expr)
        and then Invocation.Is_Parenthesized_Expression (Expr)
        and then Is_Null (Invocation.Tree (Tree_Ptr_Of (Expr).all).Prefix)
      then Inside_Parentheses (Lists.Nth_Element
        (Invocation.Tree (Tree_Ptr_Of (Expr).all).Operands, 1))
      else Expr);

   function Union (Left, Right : Value_Set) return Value_Set is
      Result : Value_Set;
      L, R : Positive := 1;

      procedure Add (Next : Value_Range) is
      begin
         if Next.Low > Next.High then
            null;
         elsif not Result.Is_Empty
           and then Next.Low <= Result.Last_Element.High + 1
         then
            Result (Result.Last_Index).High := Static_Integer'Max
              (Result.Last_Element.High, Next.High);
         else
            Result.Append (Next);
         end if;
      end Add;
   begin
      while L <= Left.Last_Index or else R <= Right.Last_Index loop
         if R > Right.Last_Index
           or else
             (L <= Left.Last_Index and then Left (L).Low <= Right (R).Low)
         then
            Add (Left (L));
            L := L + 1;
         else
            Add (Right (R));
            R := R + 1;
         end if;
      end loop;
      return Result;
   end Union;

   function Complement (Set : Value_Set) return Value_Set is
      Result : Value_Set;
      Low : Static_Integer := Everything (1).Low;
   begin
      for R of Set loop
         if R.Low > Low then
            Result.Append ((Low, R.Low - 1));
         end if;
         Low := R.High + 1;
      end loop;
      if Low <= Everything (1).High then
         Result.Append ((Low, Everything (1).High));
      end if;
      return Result;
   end Complement;

   function Intersection (Left, Right : Value_Set) return Value_Set is
     (Complement (Union (Complement (Left), Complement (Right))));

   function Difference (Left, Right : Value_Set) return Value_Set is
     (Intersection (Left, Complement (Right)));

   function Literals_Of (Sym : Sym_Ptr) return Lists.List is
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null
           or else Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Type_Decl.Tree;
         declare
            Def : constant Optional_Tree := Type_Decl.Tree
              (Tree_Ptr_Of (Next.Definition).all).Type_Definition;
         begin
            if Not_Null (Def)
              and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
              and then Tree_Ptr_Of (Qualified_Name.Tree
                (Tree_Ptr_Of (Def).all).Prefix).all in Invocation.Tree
            then
               declare
                  Operands : Lists.List renames Invocation.Tree
                    (Tree_Ptr_Of (Qualified_Name.Tree
                       (Tree_Ptr_Of (Def).all).Prefix).all).Operands;
               begin
                  if not Lists.Is_Empty (Operands)
                    and then Not_Null (Lists.Nth_Element (Operands, 1))
                    and then Tree_Ptr_Of (Lists.Nth_Element (Operands, 1)).all
                      in Invocation.Tree
                    and then Invocation."="
                      (Invocation.Tree (Tree_Ptr_Of
                         (Lists.Nth_Element (Operands, 1)).all).Kind,
                       Invocation.Container_Aggregate)
                  then
                     return Invocation.Tree (Tree_Ptr_Of
                       (Lists.Nth_Element (Operands, 1)).all).Operands;
                  end if;
               end;
            end if;
         end;
         Next := Parent (Next);
      end loop;
      return Lists.Empty_List;
   end Literals_Of;

   function Standard_Name (Sym : Sym_Ptr) return String is
   --  Return the name of the type in Standard from which Sym is made, in
   --  lower case, or ""
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Next.Enclosing_Region.Associated_Symbol /= null
           and then Sym_Name (Next.Enclosing_Region.Associated_Symbol) =
             "Standard"
         then
            return To_Lower (Sym_Name (Next));
         end if;
         Next := Parent (Next);
      end loop;
      return "";
   end Standard_Name;

   function Modulus_Of (Sym : Sym_Ptr) return Optional_Tree is
      Def : Optional_Tree;
   begin
      if Sym = null or else Is_Null (Sym.Definition)
        or else Tree_Ptr_Of (Sym.Definition).all not in Type_Decl.Tree
      then
         return Null_Optional_Tree;
      end if;
      Def := Type_Decl.Tree
        (Tree_Ptr_Of (Sym.Definition).all).Type_Definition;
      if Not_Null (Def)
        and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
        and then Subtree_Image
          (Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Id) = "Modular"
        and then Tree_Ptr_Of (Qualified_Name.Tree
          (Tree_Ptr_Of (Def).all).Prefix).all in Invocation.Tree
      then
         return Lists.Nth_Element
           (Invocation.Tree (Tree_Ptr_Of (Qualified_Name.Tree
              (Tree_Ptr_Of (Def).all).Prefix).all).Operands, 1);
      end if;
      return Null_Optional_Tree;
   end Modulus_Of;

   function Expand_Static
     (OT : Optional_Tree; From, Home : Region_Ptr; Depth : Natural := 0)
      return Optional_Tree;
   --  Replace those parts of the static expression OT, which is for region
   --  From, that are not known before the program runs, so that the result can
   --  be used in region Home.  See Expand_Local_Numbers.

   procedure Open_Static_Call
     (Func : Sym_Ptr; Actuals : Lists.List; From : Region_Ptr;
      Expr : out Optional_Tree);
   --  Set Expr to the expression of the static function Func, with the
   --  parameters replaced by their values.  It is for the region where Func
   --  is declared.  Set it to null if that is not possible.

   function Number_Literal
     (Value : Static_Integer; Pos : PSC.Source_Positions.Source_Position)
      return Optional_Tree is
     (if Value >= 0
      then Id (Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Both), Pos)
      else Invocation.Make
        (Kind => Invocation.Class_Aggregate,
         Prefix => Null_Optional_Tree,
         Operands => Lists.Make
           ((1 => Unary.Make
               (Unary.Minus_Op,
                Id (Ada.Strings.Fixed.Trim
                      (Static_Integer'Image (-Value), Ada.Strings.Both),
                    Pos)))),
         Source_Pos => Pos));

   function Discrete_Type_Of
     (OT : Optional_Tree; From : Region_Ptr) return Sym_Ptr is
   --  Return the type of OT if that is easy to see, or null.  This is for
   --  enumeration literals on the other side of a relational operator.
      Expr : constant Optional_Tree := Inside_Parentheses (OT);
      Sym, Func : Sym_Ptr;
   begin
      if Is_Null (Expr) then
         return null;
      elsif Tree_Ptr_Of (Expr).all in Identifier.Tree | Selection.Tree
        | Qualified_Name.Tree
      then
         Sym := Name_Symbol (Expr, From);
         if Sym /= null and then Sym.Kind = Object_Sym_Kind
           and then Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
         then
            return Symbol_Type (Sym);
         end if;
         Func := Static_Functions.Find (Expr, From, 0);
      elsif Tree_Ptr_Of (Expr).all in Property.Tree then
         return Type_Symbol
           (Property.Tree (Tree_Ptr_Of (Expr).all).Operand, From);
      elsif Tree_Ptr_Of (Expr).all in Invocation.Tree
        and then Not_Null (Invocation.Tree (Tree_Ptr_Of (Expr).all).Prefix)
      then
         declare
            T : Invocation.Tree renames
              Invocation.Tree (Tree_Ptr_Of (Expr).all);
         begin
            if Tree_Ptr_Of (T.Prefix).all in Property.Tree then
               return
                 (if Subtree_Image (Property.Tree
                       (Tree_Ptr_Of (T.Prefix).all).Property_Id) in
                         "@Pos" | Enum_Codes.Enum_Rep
                  then null
                  else Type_Symbol
                    (Property.Tree (Tree_Ptr_Of (T.Prefix).all).Operand,
                     From));
            end if;
            Func := Static_Functions.Find
              (T.Prefix, From, Lists.Length (T.Operands));
            if Func = null then
               return Type_Symbol (T.Prefix, From);
            end if;
         end;
      end if;
      if Func /= null then
         return Type_Symbol
           (Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
              (Operation.Tree (Tree_Ptr_Of (Func.Definition).all)
                 .Operation_Outputs, 1)).all).Param_Type,
            Func.Enclosing_Region);
      end if;
      return null;
   end Discrete_Type_Of;

   procedure Get_Subtype_Set
     (Sym : Sym_Ptr; Set : out Value_Set; Known : out Boolean;
      Ignore_Predicates : Boolean := False);

   procedure Get_Choice_Set
     (OT : Optional_Tree; Its_Type : Sym_Ptr; From : Region_Ptr;
      Set : out Value_Set; Known : out Boolean) is
      Other : Value_Set;
      Low, High : Static_Integer;
      Name : constant Optional_Tree := Inside_Parentheses (OT);
      Sym : Sym_Ptr;
   begin
      Set.Clear;
      Known := False;
      if Is_Null (Name) then
         return;
      elsif Tree_Ptr_Of (Name).all in Binary.Tree then
         declare
            T : Binary.Tree renames Binary.Tree (Tree_Ptr_Of (Name).all);
         begin
            if T.Operator = Binary.Combine_Op then
               Get_Choice_Set (T.Left_Operand, Its_Type, From, Set, Known);
               if Known then
                  Get_Choice_Set
                    (T.Right_Operand, Its_Type, From, Other, Known);
                  Set := Union (Set, Other);
               end if;
               return;
            elsif Is_Box (Name) then
               Set := Everything;
               Known := True;
               return;
            elsif Is_Interval (Name) then
               Get_Position (T.Left_Operand, Its_Type, From, Low, Known);
               if Known then
                  Get_Position (T.Right_Operand, Its_Type, From, High, Known);
               end if;
               if Known and then Low <= High then
                  Set.Append ((Low, High));
               end if;
               return;
            end if;
         end;
      elsif Tree_Ptr_Of (Name).all in Identifier.Tree | Selection.Tree
          | Qualified_Name.Tree
      then
         Sym := Type_Symbol (Name, From);
         if Sym /= null then
            if not Has_Variable_Bounds (Sym) then
               Get_Subtype_Set (Sym, Set, Known);
            end if;
            return;
         end if;
      end if;
      Get_Position (Name, Its_Type, From, Low, Known);
      if Known then
         Set.Append ((Low, Low));
      end if;
   end Get_Choice_Set;

   procedure Get_Predicate_Set
     (OT : Optional_Tree; Its_Type : Sym_Ptr; From : Region_Ptr;
      Set : out Value_Set; Known : out Boolean)
   is
   --  Set Known if OT is predicate-static, RM 3.2.4 (15/3 to 22/5).  Set
   --  contains the values of @V for which it is True.
      Expr : constant Optional_Tree := Inside_Parentheses (OT);
      Value : Static_Integer;

      function Is_Current (Name : Optional_Tree) return Boolean is
         Inner : constant Optional_Tree :=
           Inside_Parentheses (Name);
      begin
         return Not_Null (Inner)
           and then Tree_Ptr_Of (Inner).all in Identifier.Tree
           and then Sym_Name (Identifier.Tree (Tree_Ptr_Of (Inner).all)) =
             "@V";
      end Is_Current;

      procedure Get_Static_Boolean is
      begin
         Get_Position
           (Expr,
            Name_Symbol
              (Selection.Make
                 (Prefix => Identifier.Make ("Standard"),
                  Selector => Identifier.Make ("Boolean")), From),
            From, Value, Known);
         Set := (if Known and then Value = 1 then Everything
                 else Value_Ranges.Empty_Vector);
      end Get_Static_Boolean;
   begin
      Set.Clear;
      Known := False;
      if Is_Null (Expr) then
         return;
      elsif Tree_Ptr_Of (Expr).all in Unary.Tree
        and then Unary.Tree (Tree_Ptr_Of (Expr).all).Operator in Unary.Not_Op
      then
         Get_Predicate_Set
           (Unary.Tree (Tree_Ptr_Of (Expr).all).Operand, Its_Type, From, Set,
            Known);
         Set := Complement (Set);
      elsif Tree_Ptr_Of (Expr).all in Binary.Tree then
         declare
            T : Binary.Tree renames Binary.Tree (Tree_Ptr_Of (Expr).all);
            Other : Value_Set;
         begin
            case T.Operator is
               when Binary.And_Op | Binary.Or_Op | Binary.Xor_Op
                 | Binary.And_Then_Op | Binary.Or_Else_Op =>
                  Get_Predicate_Set
                    (T.Left_Operand, Its_Type, From, Set, Known);
                  if Known then
                     Get_Predicate_Set
                       (T.Right_Operand, Its_Type, From, Other, Known);
                     Set :=
                       (case T.Operator is
                           when Binary.And_Op | Binary.And_Then_Op =>
                             Intersection (Set, Other),
                           when Binary.Xor_Op =>
                             Difference
                               (Union (Set, Other), Intersection (Set, Other)),
                           when others => Union (Set, Other));
                  end if;

               when Binary.In_Op | Binary.Not_In_Op =>
                  if Is_Current (T.Left_Operand) then
                     Get_Choice_Set
                       (T.Right_Operand, Its_Type, From, Set, Known);
                     if T.Operator = Binary.Not_In_Op then
                        Set := Complement (Set);
                     end if;
                  else
                     Get_Static_Boolean;
                  end if;

               when Binary.Relational_Ops =>
                  if Is_Current (T.Left_Operand)
                    or else Is_Current (T.Right_Operand)
                  then
                     declare
                        Is_Left : constant Boolean :=
                          Is_Current (T.Left_Operand);
                        First : constant Static_Integer :=
                          Everything (1).Low;
                        Last : constant Static_Integer := Everything (1).High;

                        function To_Set (Low, High : Static_Integer)
                          return Value_Set is
                          (if Low > High then Value_Ranges.Empty_Vector
                           else Value_Ranges.To_Vector ((Low, High), 1));
                     begin
                        Get_Position
                          ((if Is_Left then T.Right_Operand
                            else T.Left_Operand), Its_Type, From, Value,
                           Known);
                        if Known then
                           Set :=
                             (case T.Operator is
                                 when Binary.Equal_Op =>
                                   To_Set (Value, Value),
                                 when Binary.NEQ_Op =>
                                   Complement (To_Set (Value, Value)),
                                 when Binary.Less_Op =>
                                   (if Is_Left then To_Set (First, Value - 1)
                                    else To_Set (Value + 1, Last)),
                                 when Binary.LEQ_Op =>
                                   (if Is_Left then To_Set (First, Value)
                                    else To_Set (Value, Last)),
                                 when Binary.Greater_Op =>
                                   (if Is_Left then To_Set (Value + 1, Last)
                                    else To_Set (First, Value - 1)),
                                 when others =>
                                   (if Is_Left then To_Set (Value, Last)
                                    else To_Set (First, Value)));
                        end if;
                     end;
                  else
                     Get_Static_Boolean;
                  end if;

               when others =>
                  null;
            end case;
         end;
      elsif Tree_Ptr_Of (Expr).all in Case_Construct.Tree
        and then Is_Current
          (Case_Construct.Tree (Tree_Ptr_Of (Expr).all).Case_Selector)
      then
         declare
            Alternatives : Lists.List renames Case_Construct.Tree
              (Tree_Ptr_Of (Expr).all).Case_Alt_List;
            Covered, Choices, Part : Value_Set;
         begin
            for I in 1 .. Lists.Length (Alternatives) loop
               declare
                  Alt : Reference.Tree renames Reference.Tree
                    (Tree_Ptr_Of (Lists.Nth_Element (Alternatives, I)).all);
               begin
                  Get_Choice_Set
                    (Lists.Nth_Element
                       (Invocation.Tree (Tree_Ptr_Of (Alt.Key).all).Operands,
                        1), Its_Type, From, Choices, Known);
                  exit when not Known;
                  Get_Predicate_Set
                    (Alt.Referent, Its_Type, From, Part, Known);
                  exit when not Known;
                  Set := Union
                    (Set, Intersection (Difference (Choices, Covered), Part));
                  Covered := Union (Covered, Choices);
               end;
            end loop;
         end;
      else
         Get_Static_Boolean;
      end if;
   end Get_Predicate_Set;

   procedure Get_Subtype_Set
     (Sym : Sym_Ptr; Set : out Value_Set; Known : out Boolean;
      Ignore_Predicates : Boolean := False)
   is
      Next : Sym_Ptr := Sym;
      Other : Value_Set;
      Is_Plain : Boolean := Ignore_Predicates;
      Has_Bounds : Boolean := False;

      procedure Get_Bound
        (Its_Sym : Sym_Ptr; Value : out Static_Integer; Is_Known : out Boolean)
      is
      begin
         Value := 0;
         Is_Known := Its_Sym /= null and then Not_Null (Its_Sym.Definition)
           and then Tree_Ptr_Of (Its_Sym.Definition).all in Obj_Decl.Tree;
         if Is_Known then
            Get_Position
              (Obj_Decl.Tree (Tree_Ptr_Of (Its_Sym.Definition).all).Obj_Value,
               Sym, Its_Sym.Enclosing_Region, Value, Is_Known);
         end if;
      end Get_Bound;

      procedure Intersect (Low, High : Static_Integer) is
      begin
         Set := Intersection
           (Set,
            (if Low > High then Value_Ranges.Empty_Vector
             else Value_Ranges.To_Vector ((Low, High), 1)));
         Has_Bounds := True;
      end Intersect;
   begin
      Set := Everything;
      Known := True;
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Is_Plain := Is_Plain or else Ends_With (Next, "@Plain")
           or else Is_Base_Subtype (Next);
         if not Is_Plain and then Hidden (Next, "Satisfies") /= null then
            if Hidden (Next, "Static_Predicate") = null
              or else Is_Null (Hidden (Next, "Satisfies").Definition)
              or else Hidden (Next, "Satisfies").Nested_Region = null
            then
               Known := False;
               return;
            end if;
            Get_Predicate_Set
              (Operation.Tree (Tree_Ptr_Of
                 (Hidden (Next, "Satisfies").Definition).all).Statements,
               Sym, Hidden (Next, "Satisfies").Nested_Region, Other, Known);
            if not Known then
               return;
            end if;
            Set := Intersection (Set, Other);
         end if;

         if not Has_Bounds and then not Is_Base_Subtype (Next)
           and then Is_Null (Modulus_Of (Next))
           and then
             (Hidden (Next, "First") /= null
              or else Hidden (Next, "Last") /= null)
         then
            declare
               Low, High : Static_Integer;
            begin
               Get_Bound (Hidden (Next, "First"), Low, Known);
               if Known then
                  Get_Bound (Hidden (Next, "Last"), High, Known);
               end if;
               if not Known then
                  return;
               end if;
               Intersect (Low, High);
            end;
         end if;

         if Next.Enclosing_Region.Associated_Symbol /= null
           and then Sym_Name (Next.Enclosing_Region.Associated_Symbol) =
             "Standard"
         then
            declare
               Name : constant String := To_Lower (Sym_Name (Next));
            begin
               if Name in "integer" | "natural" | "positive"
                   | "long_integer" | "long_long_integer"
               then
                  Intersect
                    ((if Name = "natural" then 0 elsif Name = "positive" then 1
                      else Static_Integer (Long_Long_Integer'First) + 1),
                     Static_Integer (Long_Long_Integer'Last));
               elsif Name = "short_integer" then
                  Intersect (-2**15, 2**15 - 1);
               elsif Name = "boolean" then
                  Intersect (0, 1);
               elsif Name = "character" then
                  Intersect (0, 16#FF#);
               elsif Name = "wide_character" then
                  Intersect (0, 16#FFFF#);
               else
                  Known := False;
               end if;
            end;
            return;
         end if;

         if Is_Null (Next.Definition)
           or else Tree_Ptr_Of (Next.Definition).all not in Type_Decl.Tree
         then
            Known := False;
            return;
         elsif Not_Null (Modulus_Of (Next)) then
            declare
               Modulus : Static_Integer;
            begin
               Get_Position
                 (Modulus_Of (Next), null, Next.Enclosing_Region, Modulus,
                  Known);
               if Known then
                  Intersect (0, Modulus - 1);
               end if;
               return;
            end;
         elsif Type_Decl.Tree (Tree_Ptr_Of (Next.Definition).all).Is_New_Type
           and then Has_Numeric_Range (Next)
           and then Tree_Ptr_Of (Type_Decl.Tree
             (Tree_Ptr_Of (Next.Definition).all).Type_Definition).all in
               Qualified_Name.Tree
         then
            declare
               Actuals : Lists.List renames Invocation.Tree
                 (Tree_Ptr_Of (Qualified_Name.Tree (Tree_Ptr_Of
                    (Type_Decl.Tree (Tree_Ptr_Of (Next.Definition).all)
                       .Type_Definition).all).Prefix).all).Operands;
            begin
               if Has_Bounds or else Is_Base_Subtype (Sym) then
                  return;
               end if;
               Known := not Lists.Is_Empty (Actuals)
                 and then Is_Interval (Lists.Nth_Element (Actuals, 1));
               if Known then
                  Get_Choice_Set
                    (Lists.Nth_Element (Actuals, 1), null,
                     Next.Enclosing_Region, Other, Known);
                  Set := Intersection (Set, Other);
               end if;
               return;
            end;
         end if;

         if Lists.Length (Literals_Of (Next)) > 0
           and then Type_Decl.Tree
             (Tree_Ptr_Of (Next.Definition).all).Is_New_Type
           and then Parent (Next) = null
         then
            Intersect
              (0, Static_Integer (Lists.Length (Literals_Of (Next)) - 1));
            return;
         end if;
         Next := Parent (Next);
      end loop;
      Known := False;
   end Get_Subtype_Set;

   type Bits is mod 2 ** Static_Integer'Size;

   Open_Functions : Sym_List;
   --  The static functions whose expression is being looked at.  One that
   --  calls itself is illegal, but it must not cause an endless loop.

   function Boolean_Symbol (From : Region_Ptr) return Sym_Ptr is
     (Name_Symbol
        (Selection.Make
           (Prefix => Identifier.Make ("Standard"),
            Selector => Identifier.Make ("Boolean")), From));

   function Chosen_Alternative
     (T : Case_Construct.Tree; From : Region_Ptr) return Optional_Tree is
   --  Return the dependent expression of a static case expression that has to
   --  be evaluated, or a null tree if that is not known
      Selector_Type : constant Sym_Ptr :=
        Discrete_Type_Of (T.Case_Selector, From);
      Value : Static_Integer;
      Known : Boolean;
      Choices : Value_Set;
   begin
      Get_Position (T.Case_Selector, Selector_Type, From, Value, Known);
      if Known then
         for I in 1 .. Lists.Length (T.Case_Alt_List) loop
            declare
               Alt : Reference.Tree renames Reference.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (T.Case_Alt_List, I)).all);
            begin
               Get_Choice_Set
                 (Lists.Nth_Element
                    (Invocation.Tree (Tree_Ptr_Of (Alt.Key).all).Operands, 1),
                  Selector_Type, From, Choices, Known);
               exit when not Known;
               if (for some C of Choices => Value in C.Low .. C.High) then
                  return Alt.Referent;
               end if;
            end;
         end loop;
      end if;
      return Null_Optional_Tree;
   end Chosen_Alternative;

   function Is_Real_Test
     (T : Binary.Tree; From : Region_Ptr; Value : in out Static_Integer)
      return Boolean is
   --  Return True if T is a static test of real numbers, and set Value to the
   --  position number of its result
      Truth, Known : Boolean;
   begin
      Get_Real_Test (T, From, Truth, Known);
      if Known then
         Value := Boolean'Pos (Truth);
      end if;
      return Known;
   end Is_Real_Test;

   procedure Get_Position
     (OT : Optional_Tree; Its_Type : Sym_Ptr; From : Region_Ptr;
      Value : out Static_Integer; Known : out Boolean)
   is
      Expr : constant Optional_Tree := Inside_Parentheses (OT);

      procedure Get_Literal (Name : String) is
      --  Name is that of an enumeration literal, perhaps a character
         Literals : constant Lists.List := Literals_Of (Its_Type);
         Std : constant String := Standard_Name (Its_Type);
         Plain : constant String :=
           (if Name (Name'First) = '#'
            then Name (Name'First + 1 .. Name'Last) else Name);
      begin
         for I in 1 .. Lists.Length (Literals) loop
            declare
               Next : constant String := Sym_Name
                 (Identifier.Tree
                    (Tree_Ptr_Of (Lists.Nth_Element (Literals, I)).all));
            begin
               if (if Plain (Plain'First) = '''
                   then Next = '#' & Plain
                   else To_Lower (Next) = '#' & To_Lower (Plain))
               then
                  Value := Static_Integer (I - 1);
                  Known := True;
                  return;
               end if;
            end;
         end loop;
         if not Lists.Is_Empty (Literals) then
            return;
         elsif Plain (Plain'First) = ''' then
            if Plain'Length = 3 then
               Value := Character'Pos (Plain (Plain'First + 1));
               Known := True;
            end if;
         elsif Std = "boolean" and then To_Lower (Plain) in "false" | "true"
         then
            Value := Boolean'Pos (To_Lower (Plain) = "true");
            Known := True;
         end if;
      end Get_Literal;

      procedure Get_Name is
      --  Expr is the name of a constant, a literal or a number
         Sym : Sym_Ptr;
         Last_Name : Optional_Tree := Expr;
      begin
         if Tree_Ptr_Of (Expr).all in Selection.Tree then
            Last_Name := Selection.Tree (Tree_Ptr_Of (Expr).all).Selector;
         elsif Tree_Ptr_Of (Expr).all in Qualified_Name.Tree then
            Last_Name := Qualified_Name.Tree (Tree_Ptr_Of (Expr).all).Id;
         end if;
         if Tree_Ptr_Of (Last_Name).all not in Identifier.Tree then
            return;
         end if;
         declare
            Name : constant String :=
              Sym_Name (Identifier.Tree (Tree_Ptr_Of (Last_Name).all));
         begin
            if Name'Length = 0 then
               return;
            elsif Name (Name'First) in '0' .. '9' then
               begin
                  Value := Static_Integer'Value (Name);
                  Known := True;
               exception
                  when Constraint_Error => null;  --  A real number
               end;
               return;
            elsif Name (Name'First) in '#' | ''' then
               Get_Literal (Name);
               return;
            end if;
            Sym := Name_Symbol (Expr, From);
            if Sym /= null and then Sym.Kind = Object_Sym_Kind then
               if Not_Null (Sym.Definition)
                 and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
                 and then Obj_Decl.Tree
                   (Tree_Ptr_Of (Sym.Definition).all).Is_Const
                 and then Not_Null (Obj_Decl.Tree
                   (Tree_Ptr_Of (Sym.Definition).all).Obj_Value)
                 and then Sym.Enclosing_Region /= null
               then
                  Get_Position
                    (Obj_Decl.Tree
                       (Tree_Ptr_Of (Sym.Definition).all).Obj_Value,
                     Symbol_Type (Sym), Sym.Enclosing_Region, Value, Known);
               end if;
            elsif Sym = null
              or else Sym.Kind not in Param_Sym_Kind | Component_Sym_Kind
            then
               Get_Literal (Name);
            end if;
         end;
      end Get_Name;

      procedure Get_Bound (Sym : Sym_Ptr; Attribute : String) is
         Set : Value_Set;
      begin
         Get_Subtype_Set (Sym, Set, Known, Ignore_Predicates => True);
         Known := Known and then not Set.Is_Empty;
         if Known then
            Value := (if Attribute = "@First" then Set.First_Element.Low
                      else Set.Last_Element.High);
         end if;
      end Get_Bound;

      procedure Get_Call (Func : Sym_Ptr; Actuals : Lists.List) is
      --  Get the value of a call of a static function
         Result : Optional_Tree;
      begin
         Open_Static_Call (Func, Actuals, From, Result);
         if Not_Null (Result) then
            Open_Functions.Append (Func);
            Get_Position
              (Result,
               Type_Symbol
                 (Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                    (Operation.Tree (Tree_Ptr_Of (Func.Definition).all)
                       .Operation_Outputs, 1)).all).Param_Type,
                  Func.Enclosing_Region),
               Func.Enclosing_Region, Value, Known);
            Open_Functions.Delete_Last;
         end if;
      end Get_Call;

      Other : Static_Integer;
      Choices : Value_Set;
      Func : Sym_Ptr;
   begin
      Value := 0;
      Known := False;
      if Is_Null (Expr) then
         return;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Expr).all;
      begin
         if T in Identifier.Tree | Selection.Tree | Qualified_Name.Tree then
            Func := Static_Functions.Find (Expr, From, 0);
            if Func /= null then
               Get_Call (Func, Lists.Empty_List);
            else
               Get_Name;
            end if;
         elsif T in Binary.Tree
           and then Is_Real_Test (Binary.Tree (T), From, Value)
         then
            Known := True;
         elsif T in Conditional.Tree then
            Get_Position
              (Conditional.Tree (T).Cond, Boolean_Symbol (From), From, Value,
               Known);
            if Known then
               Get_Position
                 ((if Value = 1 then Conditional.Tree (T).Then_Part
                   else Conditional.Tree (T).Else_Part),
                  Its_Type, From, Value, Known);
            end if;
         elsif T in Case_Construct.Tree then
            Get_Position
              (Chosen_Alternative (Case_Construct.Tree (T), From), Its_Type,
               From, Value, Known);
         elsif T in Binary.Tree
           and then Binary.Tree (T).Operator in Binary.In_Op
             | Binary.Not_In_Op
         then
            Get_Position
              (Binary.Tree (T).Left_Operand,
               Discrete_Type_Of (Binary.Tree (T).Left_Operand, From), From,
               Value, Known);
            if Known then
               Get_Choice_Set
                 (Binary.Tree (T).Right_Operand,
                  Discrete_Type_Of (Binary.Tree (T).Left_Operand, From), From,
                  Choices, Known);
               Value := Boolean'Pos
                 ((for some C of Choices => Value in C.Low .. C.High) =
                    (Binary.Tree (T).Operator in Binary.In_Op));
            end if;
         elsif T in Unary.Tree then
            Get_Position
              (Unary.Tree (T).Operand, Its_Type, From, Value, Known);
            case Unary.Tree (T).Operator is
               when Unary.Plus_Op  => null;
               when Unary.Minus_Op => Value := -Value;
               when Unary.Abs_Op   => Value := abs Value;
               when Unary.Not_Op   =>
                  if Known
                    and then Not_Null (Modulus_Of (Declared_Type (Its_Type)))
                  then
                     Get_Position
                       (Modulus_Of (Declared_Type (Its_Type)), null,
                        Declared_Type (Its_Type).Enclosing_Region, Other,
                        Known);
                     Value := Other - 1 - Value;
                  else
                     Known := Known and then Value in 0 .. 1;
                     Value := 1 - Value;
                  end if;
               when others         => Known := False;
            end case;
         elsif T in Binary.Tree
           and then Binary.Tree (T).Operator in Binary.Plus_Op
             | Binary.Minus_Op | Binary.Times_Op | Binary.Divide_Op
             | Binary.Mod_Op | Binary.Rem_Op | Binary.Power_Op
             | Binary.Relational_Ops | Binary.And_Op | Binary.Or_Op
             | Binary.Xor_Op | Binary.And_Then_Op | Binary.Or_Else_Op
         then
            declare
               Op : constant Binary.Binary_Operator_Enum :=
                 Binary.Tree (T).Operator;
               Left_Type : constant Sym_Ptr :=
                 (if Op in Binary.Relational_Ops
                  then Discrete_Type_Of (Binary.Tree (T).Left_Operand, From)
                  else Its_Type);
               Operand_Type : constant Sym_Ptr :=
                 (if Left_Type = null and then Op in Binary.Relational_Ops
                  then Discrete_Type_Of (Binary.Tree (T).Right_Operand, From)
                  else Left_Type);
               --  The literals of an enumeration type are not found if this is
               --  null
            begin
               Get_Position
                 (Binary.Tree (T).Left_Operand, Operand_Type, From, Value,
                  Known);
               if not Known
                 or else (Op in Binary.And_Then_Op and then Value = 0)
                 or else (Op in Binary.Or_Else_Op and then Value = 1)
               then
                  return;
               end if;
               Get_Position
                 (Binary.Tree (T).Right_Operand, Operand_Type, From, Other,
                  Known);
               if not Known then
                  return;
               end if;
               case Op is
                  when Binary.Plus_Op    => Value := Value + Other;
                  when Binary.Minus_Op   => Value := Value - Other;
                  when Binary.Times_Op   => Value := Value * Other;
                  when Binary.Divide_Op  => Value := Value / Other;
                  when Binary.Mod_Op     => Value := Value mod Other;
                  when Binary.Rem_Op     => Value := Value rem Other;
                  when Binary.Power_Op   => Value := Value ** Natural (Other);
                  when Binary.Less_Op    =>
                     Value := Boolean'Pos (Value < Other);
                  when Binary.LEQ_Op     =>
                     Value := Boolean'Pos (Value <= Other);
                  when Binary.Equal_Op   =>
                     Value := Boolean'Pos (Value = Other);
                  when Binary.NEQ_Op     =>
                     Value := Boolean'Pos (Value /= Other);
                  when Binary.GEQ_Op     =>
                     Value := Boolean'Pos (Value >= Other);
                  when Binary.Greater_Op =>
                     Value := Boolean'Pos (Value > Other);
                  --  The operands of these are of a Boolean or modular type
                  when Binary.And_Op | Binary.And_Then_Op =>
                     Value := Static_Integer (Bits (Value) and Bits (Other));
                  when Binary.Or_Op | Binary.Or_Else_Op =>
                     Value := Static_Integer (Bits (Value) or Bits (Other));
                  when others            =>
                     Value := Static_Integer (Bits (Value) xor Bits (Other));
               end case;
               if Op in Binary.Plus_Op | Binary.Minus_Op | Binary.Times_Op
                 | Binary.Power_Op
                 and then Not_Null (Modulus_Of (Declared_Type (Its_Type)))
               then
                  Get_Position
                    (Modulus_Of (Declared_Type (Its_Type)), null,
                     Declared_Type (Its_Type).Enclosing_Region, Other, Known);
                  if Known then
                     Value := Value mod Other;
                  end if;
               end if;
            end;
         elsif T in Property.Tree
           and then To_Lower (Subtree_Image (Property.Tree (T).Property_Id)) =
             "@preelaborable_initialization"
         then
            declare
               Sym : constant Sym_Ptr :=
                 Type_Symbol (Property.Tree (T).Operand, From);
            begin
               Known := Sym /= null;
               Value := Boolean'Pos
                 (Known and then
                    Preelaboration.Has_Preelaborable_Initialization
                      (Sym, From));
            end;
         elsif T in Property.Tree
           and then To_Lower (Subtree_Image (Property.Tree (T).Property_Id)) =
             "@nonblocking"
         then
            declare
               Is_True : Boolean;
            begin
               Globals.Get_Nonblocking
                 (Property.Tree (T).Operand, From, Is_True, Known);
               Value := Boolean'Pos (Is_True);
            end;
         elsif T in Property.Tree
           and then Subtree_Image (Property.Tree (T).Property_Id) in
             "@First" | "@Last"
         then
            Get_Bound
              (Type_Symbol (Property.Tree (T).Operand, From),
               Subtree_Image (Property.Tree (T).Property_Id));
         elsif T in Invocation.Tree
           and then Not_Null (Invocation.Tree (T).Prefix)
           and then not Lists.Is_Empty (Invocation.Tree (T).Operands)
         then
            declare
               Prefix : constant Optional_Tree := Invocation.Tree (T).Prefix;
               First : constant Optional_Tree :=
                 Lists.Nth_Element (Invocation.Tree (T).Operands, 1);
               Image : constant String := Subtree_Image (Prefix);

               function Ends_With (Suffix : String) return Boolean is
                 (Ada.Strings.Fixed.Tail (Image, Suffix'Length) = Suffix);
            begin
               Func := Static_Functions.Find
                 (Prefix, From, Lists.Length (Invocation.Tree (T).Operands));
               if Func /= null then
                  Get_Call (Func, Invocation.Tree (T).Operands);
               elsif Tree_Ptr_Of (Prefix).all in Property.Tree
                 and then Subtree_Image (Property.Tree
                   (Tree_Ptr_Of (Prefix).all).Property_Id) in "@Max" | "@Min"
                 and then Lists.Length (Invocation.Tree (T).Operands) = 2
               then
                  Get_Position
                    (First, Type_Symbol (Property.Tree
                       (Tree_Ptr_Of (Prefix).all).Operand, From), From, Value,
                     Known);
                  if Known then
                     Get_Position
                       (Lists.Nth_Element (Invocation.Tree (T).Operands, 2),
                        Type_Symbol (Property.Tree
                          (Tree_Ptr_Of (Prefix).all).Operand, From), From,
                        Other, Known);
                     Value :=
                       (if Ends_With ("Max")
                        then Static_Integer'Max (Value, Other)
                        else Static_Integer'Min (Value, Other));
                  end if;
               elsif Tree_Ptr_Of (Prefix).all in Property.Tree
                 and then Subtree_Image (Property.Tree
                   (Tree_Ptr_Of (Prefix).all).Property_Id) in
                     "@Pos" | "@Val" | "@Succ" | "@Pred"
               then
                  Get_Position
                    (First, Type_Symbol (Property.Tree
                       (Tree_Ptr_Of (Prefix).all).Operand, From), From, Value,
                     Known);
                  if Ends_With ("Succ") then
                     Value := Value + 1;
                  elsif Ends_With ("Pred") then
                     Value := Value - 1;
                  end if;
               elsif Tree_Ptr_Of (Prefix).all in Property.Tree
                 and then Enum_Codes.Is_Attribute
                   (Subtree_Image (Property.Tree
                      (Tree_Ptr_Of (Prefix).all).Property_Id))
               then
                  declare
                     Of_Type : constant Sym_Ptr := Type_Symbol
                       (Property.Tree (Tree_Ptr_Of (Prefix).all).Operand,
                        From);
                  begin
                     if Ends_With ("al") then
                        Get_Position (First, null, From, Other, Known);
                        if Known then
                           Enum_Codes.Get_Position_Of_Code
                             (Of_Type, Other, Value, Known);
                        end if;
                     else
                        Get_Position (First, Of_Type, From, Other, Known);
                        if Known then
                           Enum_Codes.Get_Code (Of_Type, Other, Value, Known);
                        end if;
                     end if;
                  end;
               elsif Ends_With ("""check_range""")
                 or else Ends_With ("""check_last""")
               then
                  --  The value of a constant, with its check
                  Get_Position (First, Its_Type, From, Value, Known);
               elsif Lists.Length (Invocation.Tree (T).Operands) = 1
                 and then Tree_Ptr_Of (Prefix).all in Identifier.Tree
                   | Selection.Tree | Qualified_Name.Tree
                 and then Type_Symbol (Prefix, From) /= null
               then
                  --  A conversion or a qualified expression
                  if not Has_Variable_Bounds (Type_Symbol (Prefix, From)) then
                     Get_Position
                       (First, Type_Symbol (Prefix, From), From, Value, Known);
                  end if;
               end if;
            end;
         end if;
      end;
   exception
      when Constraint_Error =>
         --  Division by zero, or a value that is too large
         Known := False;
   end Get_Position;

   function Depends_On_Variable
     (OT : Optional_Tree; From : Region_Ptr; Depth : Natural := 0)
      return Boolean is
      Sym : Sym_Ptr;
   begin
      if Is_Null (OT) or else Depth > Max_Chain then
         return False;
      elsif Tree_Ptr_Of (OT).all in Identifier.Tree | Selection.Tree
        | Qualified_Name.Tree
      then
         Sym := Name_Symbol (OT, From);
         if Sym = null or else Sym.Enclosing_Region = null then
            return False;
         elsif Sym.Kind = Param_Sym_Kind then
            return True;
         elsif Sym.Kind = Object_Sym_Kind
           and then Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
         then
            declare
               Decl : Obj_Decl.Tree renames
                 Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all);
            begin
               return Decl.Is_Var
                 or else
                   (Decl.Is_Const
                    and then Depends_On_Variable
                      (Decl.Obj_Value, Sym.Enclosing_Region, Depth + 1));
            end;
         end if;
         Sym := Type_Symbol (OT, From);
         return Sym /= null and then Has_Variable_Bounds (Sym, Depth + 1);
      end if;
      return
        (for some I in 1 .. Num_Operands (Tree_Ptr_Of (OT).all) =>
           Depends_On_Variable
             (Nth_Operand (Tree_Ptr_Of (OT).all, I), From, Depth + 1));
   end Depends_On_Variable;

   Being_Checked : Sym_List;
   --  The subtypes whose bounds are being looked at.  The checks of a bound
   --  can mention the subtype itself.

   function Has_Variable_Bounds
     (Sym : Sym_Ptr; Depth : Natural := 0) return Boolean is
      Next : Sym_Ptr := Sym;
      Result : Boolean := False;

      function Is_Variable (Bound : Sym_Ptr) return Boolean is
        (Bound /= null
         and then Not_Null (Bound.Definition)
         and then Tree_Ptr_Of (Bound.Definition).all in Obj_Decl.Tree
         and then Depends_On_Variable
           (Obj_Decl.Tree (Tree_Ptr_Of (Bound.Definition).all).Obj_Value,
            Bound.Enclosing_Region, Depth + 1));
   begin
      if Being_Checked.Contains (Sym) then
         return False;
      end if;
      Being_Checked.Append (Sym);
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Result := Is_Variable (Hidden (Next, "First"))
           or else Is_Variable (Hidden (Next, "Last"));
         exit when Result;
         Next := Parent (Next);
      end loop;
      Being_Checked.Delete_Last;
      return Result;
   end Has_Variable_Bounds;

   procedure Open_Static_Call
     (Func : Sym_Ptr; Actuals : Lists.List; From : Region_Ptr;
      Expr : out Optional_Tree)
   is
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Func.Definition).all);
      Inside : constant Region_Ptr := Func.Enclosing_Region;
      Values : Lists.List;  --  of the parameters, in order

      function Param (I : Positive) return Tree_Ptr is
        (Tree_Ptr_Of (Lists.Nth_Element (Op.Operation_Inputs, I)));

      function Param_Name (I : Positive) return String is
        (To_Lower (Subtree_Image (Param_Decl.Tree (Param (I).all).Name)));

      procedure Get_Value (I : Positive) is
         Actual, Result : Optional_Tree;
         Region : Region_Ptr := From;
         Its_Type : constant Sym_Ptr := Type_Symbol
           (Param_Decl.Tree (Param (I).all).Param_Type, Inside);
         Value : Static_Integer;
         Known : Boolean;
      begin
         for J in 1 .. Lists.Length (Actuals) loop
            declare
               Next : constant Optional_Tree := Lists.Nth_Element (Actuals, J);
            begin
               if Tree_Ptr_Of (Next).all in Reference.Tree then
                  if To_Lower (Subtree_Image
                       (Reference.Tree (Tree_Ptr_Of (Next).all).Key)) =
                    Param_Name (I)
                  then
                     Actual := Reference.Tree
                       (Tree_Ptr_Of (Next).all).Referent;
                  end if;
               elsif I = J then
                  Actual := Next;
               end if;
            end;
         end loop;
         if Is_Null (Actual) then
            Actual := Param_Decl.Tree (Param (I).all).Param_Default;
            Region := Inside;
         end if;
         if Not_Null (Actual) and then Its_Type /= null then
            if Is_Real (Its_Type) then
               if not Depends_On_Variable (Actual, Region) then
                  Result := Invocation.Make
                    (Kind => Invocation.Class_Aggregate,
                     Prefix => Null_Optional_Tree,
                     Operands => Lists.Make
                       ((1 => Expand_Static
                          (Unresolved_Copy (Actual), Region, Inside))),
                     Source_Pos => Find_Source_Pos (Actual));
               end if;
            else
               Get_Position (Actual, Its_Type, Region, Value, Known);
               if Known then
                  Result :=
                    (if Lists.Is_Empty (Literals_Of (Its_Type))
                       and then Standard_Name (Its_Type) not in
                         "boolean" | "character" | "wide_character"
                           | "wide_wide_character"
                     then Number_Literal (Value, Find_Source_Pos (Actual))
                     else Static_Literal
                       (Value, Its_Type, Inside, Find_Source_Pos (Actual)));
               end if;
            end if;
         end if;
         Lists.Append (Values, Result);
      end Get_Value;

      function Replaced (OT : Optional_Tree) return Optional_Tree is
      --  Replace the names of parameters in OT by their values
         First : Positive := 1;
         Last : Natural;
      begin
         if Is_Null (OT) then
            return OT;
         elsif Tree_Ptr_Of (OT).all in Identifier.Tree then
            for I in 1 .. Lists.Length (Values) loop
               if To_Lower (Subtree_Image (OT)) = Param_Name (I) then
                  return Unresolved_Copy (Lists.Nth_Element (Values, I));
               end if;
            end loop;
            return OT;
         end if;
         Last := Num_Operands (Tree_Ptr_Of (OT).all);
         if Tree_Ptr_Of (OT).all in Reference.Tree then
            First := 2;  --  Not the name of a parameter, or a choice
         elsif Tree_Ptr_Of (OT).all in Selection.Tree then
            Last := 1;
         end if;
         for I in First .. Last loop
            Set_Nth_Operand
              (Tree_Ptr_Of (OT).all, I,
               Replaced (Nth_Operand (Tree_Ptr_Of (OT).all, I)));
         end loop;
         return OT;
      end Replaced;
   begin
      Expr := Null_Optional_Tree;
      if Open_Functions.Contains (Func) then
         return;
      end if;
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         Get_Value (I);
         if Is_Null (Lists.Nth_Element (Values, I)) then
            return;
         end if;
      end loop;
      Expr := Replaced (Unresolved_Copy (Op.Statements));
   end Open_Static_Call;

   function Needs_Expansion
     (OT : Optional_Tree; From : Region_Ptr; Depth : Natural := 0)
      return Boolean is
   --  Return True if the static expression OT contains something whose value
   --  is not known when type descriptors are made
      Sym : Sym_Ptr;
   begin
      if Is_Null (OT) or else Depth > Max_Chain then
         return False;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Identifier.Tree | Selection.Tree | Qualified_Name.Tree then
            if Static_Functions.Find (OT, From, 0) /= null then
               return True;
            end if;
            Sym := Name_Symbol (OT, From);
            return Sym /= null and then Sym.Kind = Object_Sym_Kind
              and then Not_Null (Sym.Definition)
              and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
              and then Obj_Decl.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Is_Const
              and then Sym.Enclosing_Region /= null
              and then Needs_Expansion
                (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value,
                 Sym.Enclosing_Region, Depth + 1);
         elsif T in Conditional.Tree | Case_Construct.Tree then
            return True;
         elsif T in Invocation.Tree
           and then Not_Null (Invocation.Tree (T).Prefix)
           and then
             ((Tree_Ptr_Of (Invocation.Tree (T).Prefix).all in Property.Tree
               and then Subtree_Image (Property.Tree (Tree_Ptr_Of
                 (Invocation.Tree (T).Prefix).all).Property_Id) in
                   "@Pos" | "@Val" | "@Succ" | "@Pred")
              or else
                (Tree_Ptr_Of (Invocation.Tree (T).Prefix).all in Property.Tree
                 and then Enum_Codes.Is_Attribute
                   (Subtree_Image (Property.Tree (Tree_Ptr_Of
                      (Invocation.Tree (T).Prefix).all).Property_Id)))
              or else Static_Functions.Find
                (Invocation.Tree (T).Prefix, From,
                 Lists.Length (Invocation.Tree (T).Operands)) /= null)
         then
            return True;
         end if;
         return
           (for some I in 1 .. Num_Operands (T) =>
              Needs_Expansion (Nth_Operand (T, I), From, Depth + 1));
      end;
   end Needs_Expansion;

   function Expand_Static
     (OT : Optional_Tree; From, Home : Region_Ptr; Depth : Natural := 0)
      return Optional_Tree
   is
      Sym, Func : Sym_Ptr;
      Value : Static_Integer;
      Known : Boolean;
      Result : Optional_Tree := OT;

      procedure Expand_Call (Func : Sym_Ptr; Actuals : Lists.List) is
         Expr : Optional_Tree;
      begin
         Open_Static_Call (Func, Actuals, From, Expr);
         if Not_Null (Expr) then
            Open_Functions.Append (Func);
            Result := Invocation.Make
              (Kind => Invocation.Class_Aggregate,
               Prefix => Null_Optional_Tree,
               Operands => Lists.Make
                 ((1 => Expand_Static
                    (Expr, Func.Enclosing_Region, Home, Depth + 1))),
               Source_Pos => Find_Source_Pos (OT));
            Open_Functions.Delete_Last;
         end if;
      end Expand_Call;
   begin
      if Is_Null (OT) or else Depth > Max_Chain then
         return OT;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Identifier.Tree | Selection.Tree then
            Func := Static_Functions.Find (OT, From, 0);
            if Func /= null then
               Expand_Call (Func, Lists.Empty_List);
               return Result;
            end if;
            Sym := Name_Symbol (OT, From);
            if (Is_Named_Number (Sym)
                and then Tree_Ptr_Of (Obj_Decl.Tree
                  (Tree_Ptr_Of (Sym.Definition).all).Obj_Value).all not in
                    Identifier.Tree
                and then Sym.Enclosing_Region.Kind /= Module_Region_Kind)
              or else (Sym /= null and then Needs_Expansion (OT, From))
            then
               return Expand_Static
                 (Unresolved_Copy (Obj_Decl.Tree
                    (Tree_Ptr_Of (Sym.Definition).all).Obj_Value),
                  Sym.Enclosing_Region, Home, Depth + 1);
            elsif From /= Home and then Sym /= null
              and then Sym.Enclosing_Region /= null
            then
               if Sym.Kind = Type_Sym_Kind then
                  return Reference_To (Sym, Home, Find_Source_Pos (OT));
               elsif Sym.Kind = Object_Sym_Kind
                 and then Not_Null (Sym.Definition)
                 and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
                 and then Not_Null (Obj_Decl.Tree
                   (Tree_Ptr_Of (Sym.Definition).all).Obj_Value)
                 and then Obj_Decl.Tree
                   (Tree_Ptr_Of (Sym.Definition).all).Is_Const
               then
                  return Expand_Static
                    (Unresolved_Copy (Obj_Decl.Tree
                       (Tree_Ptr_Of (Sym.Definition).all).Obj_Value),
                     Sym.Enclosing_Region, Home, Depth + 1);
               end if;
            end if;
            return OT;
         elsif T in Conditional.Tree then
            Get_Position
              (Conditional.Tree (T).Cond, Boolean_Symbol (From), From, Value,
               Known);
            return
              (if Known
               then Expand_Static
                 ((if Value = 1 then Conditional.Tree (T).Then_Part
                   else Conditional.Tree (T).Else_Part),
                  From, Home, Depth + 1)
               else OT);
         elsif T in Case_Construct.Tree then
            Result := Chosen_Alternative (Case_Construct.Tree (T), From);
            return
              (if Is_Null (Result) then OT
               else Expand_Static (Result, From, Home, Depth + 1));
         elsif T in Invocation.Tree
           and then Not_Null (Invocation.Tree (T).Prefix)
         then
            Func := Static_Functions.Find
              (Invocation.Tree (T).Prefix, From,
               Lists.Length (Invocation.Tree (T).Operands));
            if Func /= null then
               Expand_Call (Func, Invocation.Tree (T).Operands);
               return Result;
            elsif Tree_Ptr_Of (Invocation.Tree (T).Prefix).all in Property.Tree
              and then Subtree_Image (Property.Tree (Tree_Ptr_Of
                (Invocation.Tree (T).Prefix).all).Property_Id) in
                  "@Pos" | Enum_Codes.Enum_Rep
            then
               Get_Position (OT, null, From, Value, Known);
               if Known then
                  return Number_Literal (Value, Find_Source_Pos (OT));
               end if;
            end if;
         end if;
         if T in Unary.Tree | Binary.Tree | Invocation.Tree
           or else (From /= Home and then T in Property.Tree)
         then
            for I in 1 .. Num_Operands (T) loop
               if not (T in Property.Tree and then I > 1) then
                  Set_Nth_Operand
                    (T, I,
                     Expand_Static
                       (Nth_Operand (T, I), From, Home, Depth + 1));
               end if;
            end loop;
         end if;
      end;
      return OT;
   end Expand_Static;

   procedure Expand_Local_Numbers
     (Def : Optional_Tree; From : Region_Ptr) is

      function Expanded (OT : Optional_Tree; Is_Discrete : Boolean)
        return Optional_Tree is
         Value : Static_Integer;
         Known : Boolean;
      begin
         if Not_Null (OT) and then Is_Interval (OT) then
            for I in 1 .. 2 loop
               Set_Nth_Operand
                 (Tree_Ptr_Of (OT).all, I,
                  Expanded
                    (Nth_Operand (Tree_Ptr_Of (OT).all, I), Is_Discrete));
            end loop;
            return OT;
         elsif Is_Discrete and then Needs_Expansion (OT, From) then
            Get_Position (OT, null, From, Value, Known);
            if Known then
               return Number_Literal (Value, Find_Source_Pos (OT));
            end if;
         end if;
         return Expand_Static (OT, From, Home => From);
      end Expanded;

   begin  --  Expand_Local_Numbers
      if Tree_Ptr_Of (Def).all in Qualified_Name.Tree
        and then Tree_Ptr_Of (Qualified_Name.Tree
          (Tree_Ptr_Of (Def).all).Prefix).all in Invocation.Tree
        and then Subtree_Image
          (Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Id) in
            "Integer" | "Modular" | "Float" | "Fixed"
      then
         declare
            Kind : constant String := Subtree_Image
              (Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Id);
            Instance : Invocation.Tree renames Invocation.Tree
              (Tree_Ptr_Of (Qualified_Name.Tree
                 (Tree_Ptr_Of (Def).all).Prefix).all);
            Params : Lists.List;
         begin
            if Instance.Sem_Info = null then
               for I in 1 .. Lists.Length (Instance.Operands) loop
                  Lists.Append
                    (Params,
                     Expanded
                       (Lists.Nth_Element (Instance.Operands, I),
                        Is_Discrete => Kind in "Integer" | "Modular"
                          or else (Kind = "Float" and then I = 1)));
               end loop;
               Instance.Operands := Params;
            end if;
         end;
      end if;
   end Expand_Local_Numbers;

   function Fixed_Point_Parameters (Def : Optional_Tree) return Lists.List is
   --  If Def is Fixeds (Delta, Digits, Small).Fixed, or only the prefix, then
   --  return the parameters, else an empty list
   begin
      if Is_Null (Def) then
         return Lists.Empty_List;
      elsif Tree_Ptr_Of (Def).all in Type_Decl.Tree then
         return Fixed_Point_Parameters
           (Type_Decl.Tree (Tree_Ptr_Of (Def).all).Type_Definition);
      elsif Tree_Ptr_Of (Def).all in Qualified_Name.Tree then
         return Fixed_Point_Parameters
           (Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Prefix);
      elsif Tree_Ptr_Of (Def).all in Invocation.Tree
        and then Ada.Strings.Fixed.Tail (Subtree_Image
          (Invocation.Tree (Tree_Ptr_Of (Def).all).Prefix), 6) = "Fixeds"
      then
         return Invocation.Tree (Tree_Ptr_Of (Def).all).Operands;
      else
         return Lists.Empty_List;
      end if;
   end Fixed_Point_Parameters;

   function Is_Fixed_Point (OT : Optional_Tree) return Boolean is
     (not Lists.Is_Empty (Fixed_Point_Parameters (OT)));

   function Is_Variable_Fixed_Point
     (OT : Optional_Tree; From : Region_Ptr) return Boolean is
      Params : constant Lists.List := Fixed_Point_Parameters (OT);
   begin
      return (for some I in 1 .. Lists.Length (Params) =>
                Depends_On_Variable (Lists.Nth_Element (Params, I), From));
   end Is_Variable_Fixed_Point;

   procedure Check_Fixed_Point (T : Type_Decl.Tree; From : Region_Ptr) is
      use type Rationals.Rational;
      Params : constant Lists.List :=
        Fixed_Point_Parameters (T.Type_Definition);
      Delta_Value, Small_Value : Rationals.Rational;
      Delta_Known, Small_Known : Boolean;

      procedure Check
        (OT : Optional_Tree; What : String; Value : out Rationals.Rational;
         Known : out Boolean) is
      --  Check that OT is static, real, and greater than zero
         Is_Real : Boolean;
      begin
         Get_Number (OT, From, Value, Is_Real, Known);
         if not Known then
            if Depends_On_Variable (OT, From) then
               Sem_Error (OT, "the " & What & " of a fixed point type must "
                          & "be static");
            end if;
         elsif not Is_Real then
            Sem_Error (OT, "the " & What & " of a fixed point type must be "
                       & "a real number");
            Known := False;
         elsif Value <= Rationals.Zero then
            Sem_Error (OT, "the " & What & " of a fixed point type must be "
                       & "greater than zero");
            Known := False;
         end if;
      end Check;

      function Is_Power_Of_Ten (Value : Rationals.Rational) return Boolean is
         Ten : constant Rationals.Rational := Rationals.Value ("10");
      begin
         for Exponent in -100 .. 100 loop
            if Value = Ten ** Exponent then
               return True;
            end if;
         end loop;
         return False;
      end Is_Power_Of_Ten;
   begin
      if Not_Null (T.Formal) or else Lists.Length (Params) < 2 then
         return;
      end if;
      Check
        (Lists.Nth_Element (Params, 1), "delta", Delta_Value, Delta_Known);
      if Lists.Length (Params) = 2 then
         --  A decimal type
         if Delta_Known and then not Is_Power_Of_Ten (Delta_Value) then
            Sem_Error
              (Lists.Nth_Element (Params, 1),
               "the delta of a decimal fixed point type must be a power "
               & "of ten");
         end if;
      elsif Tree_Ptr_Of (Lists.Nth_Element (Params, 3)).all in Invocation.Tree
        and then Ada.Strings.Fixed.Index (Subtree_Image (Invocation.Tree
          (Tree_Ptr_Of (Lists.Nth_Element (Params, 3)).all).Prefix),
            """binary_small""") > 0
      then
         null;  --  The small is not specified
      else
         Check
           (Lists.Nth_Element (Params, 3), "small", Small_Value, Small_Known);
         if Delta_Known and then Small_Known
           and then Small_Value > Delta_Value
         then
            Sem_Error
              (Lists.Nth_Element (Params, 3),
               "the small of a fixed point type must not be greater than "
               & "its delta");
         end if;
      end if;
   end Check_Fixed_Point;

   procedure Check_Predicate (Func : Operation.Tree; Region : Region_Ptr) is
      Name : constant String := Subtree_Image (Func.Name);
      Suffix : constant String := "@Satisfies";
      Sym : Sym_Ptr;

      procedure Check_Names (OT : Optional_Tree) is
      --  RM 3.2.4 (24)
         Other : Sym_Ptr;
      begin
         if Is_Null (OT) then
            return;
         elsif Tree_Ptr_Of (OT).all in Identifier.Tree | Selection.Tree
           | Qualified_Name.Tree
         then
            Other := Type_Symbol (OT, Region);
            if Other /= null and then Other /= Sym
              and then
                (for some S of Predicate_Owners (Other) => S = Sym)
            then
               Sem_Error
                 (OT, "the predicate of " & Sym_Name (Sym) &
                    " also applies to this subtype, so it cannot mention it");
            end if;
            return;
         end if;
         for I in 1 .. Num_Operands (Tree_Ptr_Of (OT).all) loop
            Check_Names (Nth_Operand (Tree_Ptr_Of (OT).all, I));
         end loop;
      end Check_Names;

      Set, Its_Range : Value_Set;
      Known : Boolean;
   begin
      if Name'Length <= Suffix'Length
        or else Ada.Strings.Fixed.Tail (Name, Suffix'Length) /= Suffix
      then
         return;
      end if;
      Sym := Type_Symbol
        (Identifier.Make
           (Name (Name'First .. Name'Last - Suffix'Length)), Region);
      if Sym = null then
         return;
      end if;
      Check_Names (Func.Statements);
      if Hidden (Sym, "Static_Predicate") /= null and then Is_Scalar (Sym) then
         Get_Subtype_Set
           (Declared_Type (Sym), Its_Range, Known, Ignore_Predicates => True);
         if not Known then
            return;  --  Not a discrete type, or a formal type
         end if;
         Get_Predicate_Set (Func.Statements, Sym, Region, Set, Known);
         if not Known then
            Sem_Error
              (Func.Statements, "the predicate of " & Sym_Name (Sym) &
                 " is not static; use Dynamic_Predicate");
         end if;
      end if;
   end Check_Predicate;

   function Static_Values (Sym : Sym_Ptr) return Static_Subtype is
   begin
      return Result : Static_Subtype do
         if Sym /= null then
            Get_Subtype_Set (Sym, Result.Values, Result.Is_Known);
         end if;
      end return;
   end Static_Values;

   function Static_Attribute
     (T : Property.Tree; From : Region_Ptr) return Optional_Tree
   is
      Value, Known : Boolean;
   begin
      if To_Lower (Subtree_Image (T.Property_Id)) not in
        "@nonblocking" | "@preelaborable_initialization"
      then
         return Null_Optional_Tree;
      end if;
      if To_Lower (Subtree_Image (T.Property_Id)) /= "@nonblocking" then
         Preelaboration.Check_Attribute (T, From);
      end if;
      Get_Truth (Optional (T), From, Value, Known);
      return
        (if Known
         then Static_Literal
           (Boolean'Pos (Value), Boolean_Symbol (From), From,
            Find_Source_Pos (T.Operand))
         else Null_Optional_Tree);
   end Static_Attribute;

   procedure Get_Truth
     (OT : Optional_Tree; From : Region_Ptr; Value, Known : out Boolean) is
      Position : Static_Integer;
   begin
      Get_Position (OT, Boolean_Symbol (From), From, Position, Known);
      Value := Known and then Position = 1;
   end Get_Truth;

   function Has_Dynamic_Predicate (Sym : Sym_Ptr) return Boolean is
     (Sym /= null
      and then
        (for some S of Predicate_Owners (Sym) =>
           Hidden (S, "Static_Predicate") = null));

   function Inherited_Literal
     (T : Selection.Tree; From : Region_Ptr) return Optional_Tree
   is
      Pkg, Next : Sym_Ptr;
      Pos : constant Position := Find_Source_Pos (T.Prefix);
      Result : Optional_Tree;
   begin
      if Tree_Ptr_Of (T.Prefix).all not in Identifier.Tree | Selection.Tree
        or else Tree_Ptr_Of (T.Selector).all not in Identifier.Tree
      then
         return Null_Optional_Tree;
      end if;
      Pkg := Name_Symbol (T.Prefix, From);
      if Pkg = null or else Pkg.Kind /= Module_Sym_Kind
        or else Pkg.Nested_Region = null
        or else not Is_Strict_Ada_Region (Pkg.Nested_Region)
        or else Lookup_In_Region
          (Pkg.Nested_Region,
           Identifier.Tree (Tree_Ptr_Of (T.Selector).all).Str) /= null
      then
         return Null_Optional_Tree;
      end if;
      for I in 1 .. Num_Symbols_In_Region (Pkg.Nested_Region) loop
         Next := Nth_Symbol_In_Region (Pkg.Nested_Region, I);
         if Next.Kind = Type_Sym_Kind and then Not_Null (Next.Definition)
           and then Tree_Ptr_Of (Next.Definition).all in Type_Decl.Tree
           and then Type_Decl.Tree
             (Tree_Ptr_Of (Next.Definition).all).Is_New_Type
         then
            declare
               Literals : constant Lists.List := Literals_Of (Next);
            begin
               for J in 1 .. Lists.Length (Literals) loop
                  if Sym_Name (Identifier.Tree (Tree_Ptr_Of
                       (Lists.Nth_Element (Literals, J)).all)) =
                    "#" & Sym_Name
                      (Identifier.Tree (Tree_Ptr_Of (T.Selector).all))
                  then
                     if Not_Null (Result) then
                        --  TBD: The literals of two types
                        return Null_Optional_Tree;
                     end if;
                     Result := Call
                       (Property.Make
                          (Operand => Selection.Make
                             (Prefix => Copy_Tree (T.Prefix),
                              Selector => Id (Sym_Name (Next), Pos)),
                           Property_Id => Id ("@Val", Pos),
                           Source_Pos => Pos),
                        Lists.Make ((1 => Number_Literal
                          (Static_Integer (J) - 1, Pos))), Pos);
                  end if;
               end loop;
            end;
         end if;
      end loop;
      return Result;
   end Inherited_Literal;

   function Static_Literal
     (Position : Static_Integer; Sym : Sym_Ptr; From : Region_Ptr;
      Pos : PSC.Source_Positions.Source_Position) return Optional_Tree is
      Literals : constant Lists.List := Literals_Of (Sym);
      Image : constant String :=
        Ada.Strings.Fixed.Trim (Static_Integer'Image (Position),
                                Ada.Strings.Both);
      Value : constant Optional_Tree :=
        (if not Lists.Is_Empty (Literals)
         then Id
           (Sym_Name (Identifier.Tree (Tree_Ptr_Of (Lists.Nth_Element
              (Literals, Natural (Position) + 1)).all)), Pos)
         elsif Standard_Name (Sym) = "boolean"
         then Id ((if Position = 0 then "#False" else "#True"), Pos)
         elsif Position >= 0 then Id (Image, Pos)
         else Unary.Make
           (Unary.Minus_Op, Id (Image (Image'First + 1 .. Image'Last), Pos)));
   begin
      return
        (if Standard_Name (Sym) in "character" | "wide_character"
           and then Position in 32 .. 126
         then Qualified
           (Reference_To (Declared_Type (Sym), From, Pos),
            Id ("'" & Character'Val (Position) & "'", Pos), Pos)
         elsif Standard_Name (Sym) in "character" | "wide_character"
         then Call
           (Property.Make
              (Operand => Reference_To (Sym, From, Pos),
               Property_Id => Id ("@Val", Pos), Source_Pos => Pos),
            Lists.Make ((1 => Value)), Pos)
         else Qualified (Reference_To (Declared_Type (Sym), From, Pos), Value,
                         Pos));
   end Static_Literal;

   --------------------------
   -- Container aggregates --
   --------------------------

   function Are_Same_Type (Left, Right : Sym_Ptr) return Boolean is
   --  The partial and the full view are different symbols
     (Left = Right
      or else
        (Left /= null and then Right /= null
         and then Sym_Name (Left) = Sym_Name (Right)
         and then Left.Enclosing_Region /= null
         and then Right.Enclosing_Region /= null
         and then Left.Enclosing_Region.Associated_Symbol =
           Right.Enclosing_Region.Associated_Symbol));

   function Is_Modular (Sym : Sym_Ptr) return Boolean is
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         if Not_Null (Modulus_Of (Next)) then
            return True;
         end if;
         Next := Parent (Next);
      end loop;
      return False;
   end Is_Modular;

   function Is_Signed_Integer (Sym : Sym_Ptr) return Boolean is
     (Sym /= null
      and then
        (Has_Numeric_Range (Sym)
         or else Standard_Name (Sym) in
           "integer" | "natural" | "positive" | "long_integer"
             | "short_integer" | "long_long_integer"));

   function Param_Type_Of (Op : Sym_Ptr; N : Positive) return Optional_Tree is
   --  Return the subtype mark of parameter N of the operation Op, or a null
   --  tree
      Param : constant Optional_Tree := Lists.Nth_Element
        (Operation.Tree (Tree_Ptr_Of (Op.Definition).all).Operation_Inputs, N);
   begin
      return
        (if Tree_Ptr_Of (Param).all in Param_Decl.Tree
         then Param_Decl.Tree (Tree_Ptr_Of (Param).all).Param_Type
         else Null_Optional_Tree);
   end Param_Type_Of;

   function Param_Subtype (Op : Sym_Ptr; N : Positive) return Sym_Ptr is
     (Type_Symbol (Param_Type_Of (Op, N), Op.Enclosing_Region));

   function Have_Same_Type (Left, Right : Sym_Ptr) return Boolean is
   --  The same for two subtypes.  Those in Standard are types of the engine,
   --  which does not know that Natural and Positive are subtypes of Integer.
     (Are_Same_Type (Declared_Type (Left), Declared_Type (Right))
      or else
        (Left /= null and then Right /= null
         and then not Is_Strict_Ada_Region
           (Declared_Type (Left).Enclosing_Region)
         and then not Is_Strict_Ada_Region
           (Declared_Type (Right).Enclosing_Region)
         --  Not for a type derived from Integer
         and then Standard_Name (Declared_Type (Left)) in
           "integer" | "natural" | "positive"
         and then Standard_Name (Declared_Type (Right)) in
           "integer" | "natural" | "positive"));

   function Is_In_Library (Pos : Position) return Boolean is
     (Ada.Strings.Fixed.Index
        (Strings.To_String (Strings.To_U_String (Pos.File)), "/ada_rts/") > 0);

   function Num_Aggregate_Params (Aspect : String) return Natural is
     (if Aspect = "Empty" then 0
      elsif Aspect in "Add_Unnamed" | "New_Indexed" then 2
      else 3);

   function Fits_Aggregate_Aspect
     (Op, Owner : Sym_Ptr; Aspect : String) return Boolean is
   --  Return True if the operation Op has the right profile for the given
   --  part of the aspect Aggregate of type Owner, RM 4.3.5 (6-10).  The
   --  modes do not matter for this choice, 4.3.5 (9.1/7).
      T : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Op.Definition).all);
      Num : constant Natural := Lists.Length (T.Operation_Inputs);

      function Is_Key (Its_Type : Sym_Ptr) return Boolean is
        (Is_Signed_Integer (Its_Type)
         or else (Its_Type /= null and then Is_Scalar (Its_Type)));
   begin
      if (for some I in 1 .. Num =>
            Tree_Ptr_Of (Lists.Nth_Element (T.Operation_Inputs, I)).all
              not in Param_Decl.Tree)
      then
         return False;
      elsif Aspect in "Empty" | "New_Indexed" then
         return Lists.Length (T.Operation_Outputs) = 1
           and then
             (Num = Num_Aggregate_Params (Aspect)
              or else
                (Aspect = "Empty" and then Num = 1
                 and then Is_Signed_Integer (Param_Subtype (Op, 1))))
           and then Are_Same_Type
             (Declared_Type (Result_Type (Op)), Owner)
           and then
             (if Aspect = "New_Indexed"
              then Is_Key (Param_Subtype (Op, 1))
                and then Is_Key (Param_Subtype (Op, 2)));
      else
         return Lists.Is_Empty (T.Operation_Outputs)
           and then Num = Num_Aggregate_Params (Aspect)
           and then Are_Same_Type
             (Declared_Type (Param_Subtype (Op, 1)), Owner)
           and then not
             (Is_In_Library (Find_Source_Pos (Op.Definition))
              and then Are_Same_Type
                (Declared_Type (Param_Subtype (Op, Num)), Owner))
           --  Our Vectors still have Append for a whole vector as well
           and then
             (if Aspect = "Assign_Indexed"
              then Is_Key (Param_Subtype (Op, 2)));
      end if;
   end Fits_Aggregate_Aspect;

   function Next_Aggregate_Op
     (From, Owner : Sym_Ptr; Aspect : String) return Sym_Ptr is
   --  Return the first operation in the list of homonyms starting with From
   --  that has the right profile, or null
      Op : Sym_Ptr := From;
   begin
      while Op /= null
        and then not
          (Op.Kind = Operation_Sym_Kind
           and then Not_Null (Op.Definition)
           and then Tree_Ptr_Of (Op.Definition).all in Operation.Tree
           and then Fits_Aggregate_Aspect (Op, Owner, Aspect))
      loop
         Op := Next_Homonym_In_Region (Op);
      end loop;
      return Op;
   end Next_Aggregate_Op;

   procedure Find_Aggregate_Op
     (Sym : Sym_Ptr; Aspect : String; Op, Owner : out Sym_Ptr) is
   --  Set Op to the operation given for part of the aspect Aggregate of type
   --  Sym, such as "Add_Named", and Owner to the type for which it is
   --  declared: Sym or an ancestor.  Set both to null if there is none.
      Name : constant String := Aspect_Name (Sym, "Agg_" & Aspect);
      Next : Sym_Ptr := Sym;
   begin
      Op := null;
      Owner := null;
      if Name = "" then
         return;
      end if;
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Owner := Declared_Type (Next);
         exit when Owner = null or else Owner.Enclosing_Region = null;
         Op := Next_Aggregate_Op
           (Lookup_In_Region
              (Owner.Enclosing_Region, Strings.String_Lookup (Name)),
            Owner, Aspect);
         if Op /= null then
            return;
         end if;
         Next := Record_Parent (Owner);
      end loop;
      Op := null;
      Owner := null;
   end Find_Aggregate_Op;

   procedure Check_Put_Image_Aspect
     (Hidden_Name : String; From : Region_Ptr; Pos : Position) is
      Marker : constant String := "@Put_Image_Name";
      Sym, Op : Sym_Ptr;

      function Fits (Op : Sym_Ptr) return Boolean is
      --  Return True if Op is a procedure with the right parameters
      begin
         if Op.Kind /= Operation_Sym_Kind or else Is_Null (Op.Definition)
           or else Tree_Ptr_Of (Op.Definition).all not in Operation.Tree
         then
            return False;
         end if;
         declare
            T : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Op.Definition).all);

            function Param (N : Positive) return Param_Decl.Tree is
              (Param_Decl.Tree (Tree_Ptr_Of
                 (Lists.Nth_Element (T.Operation_Inputs, N)).all));
         begin
            return Lists.Is_Empty (T.Operation_Outputs)
              and then Lists.Length (T.Operation_Inputs) = 2
              and then Param_Decl.Param_Is_Var (Param (1).Kind)
              and then not Param_Decl.Param_Is_Var (Param (2).Kind)
              and then Param_Subtype (Op, 1) /= null
              and then Sym_Name (Declared_Type (Param_Subtype (Op, 1))) =
                "Root_Buffer_Type"
              and then Have_Same_Type (Param_Subtype (Op, 2), Sym);
         end;
      end Fits;
   begin
      if Ada.Strings.Fixed.Tail (Hidden_Name, Marker'Length) /= Marker then
         return;
      end if;
      Sym := Type_Symbol
        (Id (Hidden_Name
               (Hidden_Name'First .. Hidden_Name'Last - Marker'Length), Pos),
         From);
      if Sym = null then
         return;
      end if;
      Op := Lookup_In_Region
        (Sym.Enclosing_Region,
         Strings.String_Lookup (Aspect_Name (Sym, "Put_Image_Name")));
      if Op = null then
         --  Declared elsewhere, or not at all
         return;
      end if;
      while Op /= null loop
         if Fits (Op) then
            return;
         end if;
         Op := Next_Homonym_In_Region (Op);
      end loop;
      Legality_Error
        ("Put_Image must denote a procedure with an ""in out"" parameter of "
         & "type Ada.Strings.Text_Buffers.Root_Buffer_Type'Class and an "
         & """in"" parameter of type " & Sym_Name (Sym), Pos);
   end Check_Put_Image_Aspect;

   procedure Check_Aggregate_Aspect
     (Hidden_Name : String; From : Region_Ptr; Pos : Position) is
      Marker : constant String := "@Agg_";
      Place : constant Natural :=
        Ada.Strings.Fixed.Index (Hidden_Name, Marker, Ada.Strings.Backward);
      Sym, Op, Owner, Other, Other_Owner : Sym_Ptr;

      function Type_Of (Func : Sym_Ptr; N : Positive) return Sym_Ptr is
        (Param_Subtype (Func, N));

      function Kind_Of (Func : Sym_Ptr; N : Positive)
        return Param_Decl.Param_Kind is
        (Param_Decl.Tree (Tree_Ptr_Of
           (Lists.Nth_Element (Operation.Tree
              (Tree_Ptr_Of (Func.Definition).all).Operation_Inputs, N)).all)
            .Kind);

      function Num_Params (Func : Sym_Ptr) return Natural is
        (Lists.Length (Operation.Tree
           (Tree_Ptr_Of (Func.Definition).all).Operation_Inputs));

      function Last_Type (Func : Sym_Ptr) return Sym_Ptr is
        (if Num_Params (Func) = 0 then null
         else Type_Of (Func, Num_Params (Func)));

      function Differ (Left, Right : Sym_Ptr) return Boolean is
      --  Return True if these are certainly different types
        (Left /= null and then Right /= null
         and then not Have_Same_Type (Left, Right));
   begin
      if Place = 0 then
         return;
      end if;
      Sym := Type_Symbol
        (Id (Hidden_Name (Hidden_Name'First .. Place - 1), Pos), From);
      if Sym = null then
         return;
      end if;
      declare
         Aspect : constant String :=
           Hidden_Name (Place + Marker'Length .. Hidden_Name'Last);
         Name : constant String := Aspect_Name (Sym, "Agg_" & Aspect);

         function Expected return String is
           (if Aspect = "Empty"
            then "a function without parameters, or with one of a signed "
              & "integer type, and result type " & Sym_Name (Sym)
            elsif Aspect = "New_Indexed"
            then "a function with two parameters of the same discrete type "
              & "and result type " & Sym_Name (Sym)
            else "a procedure with an ""in out"" parameter of type "
              & Sym_Name (Sym) & " and "
              & (if Aspect = "Add_Unnamed" then "one ""in"" parameter"
                 else "two ""in"" parameters, for the key and the element"));
      begin
         if Is_Array (Sym) then
            if Aspect = "Empty" then
               Legality_Error
                 ("Aggregate cannot be specified for an array type", Pos);
            end if;
            return;
         end if;
         Find_Aggregate_Op (Sym, Aspect, Op, Owner);
         if Op = null then
            Legality_Error (Aspect & " must denote " & Expected, Pos);
            return;
         end if;

         Other := Next_Aggregate_Op
           (Next_Homonym_In_Region (Op), Owner, Aspect);
         while Other /= null loop
            --  The declaration and the body can both have a symbol
            if Num_Params (Op) /= Num_Params (Other)
              or else Differ (Last_Type (Op), Last_Type (Other))
            then
               Legality_Error
                 (Aspect & " must denote exactly one subprogram, but there "
                  & "are several called " & Name & " that fit", Pos);
               return;
            end if;
            Other := Next_Aggregate_Op
              (Next_Homonym_In_Region (Other), Owner, Aspect);
         end loop;

         for I in 1 .. Num_Params (Op) loop
            if Param_Decl.Param_Is_Var (Kind_Of (Op, I)) /=
                (I = 1 and then Aspect not in "Empty" | "New_Indexed")
              or else (I = 1 and then Kind_Of (Op, I) in
                Param_Decl.Out_Param | Param_Decl.Ref_Out_Param)
            then
               Legality_Error (Aspect & " must denote " & Expected, Pos);
               return;
            elsif Kind_Of (Op, I) in Param_Decl.Ref_Param_Kinds then
               Legality_Error
                 (Aspect & " cannot denote a subprogram with an ""aliased"" "
                  & "parameter", Pos);
               return;
            end if;
         end loop;

         if Aspect = "New_Indexed"
           and then Differ (Type_Of (Op, 1), Type_Of (Op, 2))
         then
            Legality_Error (Aspect & " must denote " & Expected, Pos);
         elsif Aspect = "Assign_Indexed" then
            Find_Aggregate_Op (Sym, "New_Indexed", Other, Other_Owner);
            if Other /= null
              and then Differ (Type_Of (Op, 2), Type_Of (Other, 1))
            then
               Legality_Error
                 ("The keys of New_Indexed and Assign_Indexed must have the "
                  & "same type", Pos);
            end if;
         end if;
         if Aspect in "Assign_Indexed" | "Add_Named" then
            Find_Aggregate_Op (Sym, "Add_Unnamed", Other, Other_Owner);
            if Other /= null
              and then Differ (Last_Type (Op), Last_Type (Other))
            then
               Legality_Error
                 ("The elements of Add_Unnamed and " & Aspect
                  & " must have the same type", Pos);
            end if;
         end if;
      end;
   end Check_Aggregate_Aspect;

   function Has_Aggregate_Aspect (Sym : Sym_Ptr) return Boolean is
     (Aspect_Name (Outside_Type (Declared_Type (Sym)), "Agg_Empty") /= "");

   function Is_Integer_Literal (OT : Optional_Tree) return Boolean is
      Value : constant Optional_Tree := Inside_Parentheses (OT);
   begin
      if Is_Null (Value) then
         return False;
      elsif Tree_Ptr_Of (Value).all in Unary.Tree then
         return Is_Integer_Literal
           (Unary.Tree (Tree_Ptr_Of (Value).all).Operand);
      else
         return Tree_Ptr_Of (Value).all in Identifier.Tree
           and then Sym_Name (Identifier.Tree
             (Tree_Ptr_Of (Value).all)) (1) in '0' .. '9'
           and then Position_Of (Sym_Name (Identifier.Tree
             (Tree_Ptr_Of (Value).all)), ".") = 0;
      end if;
   end Is_Integer_Literal;

   procedure Expand_Container_Aggregate
     (Sym : Sym_Ptr; Is_Class_Wide : Boolean; Items : Lists.List;
      From : Region_Ptr; Pos : Position;
      Result : out Optional_Tree;
      Problem : out Strings.U_String; Place : out Position)
   is
      Object_Name : constant String := "C@1";
      Whole_Type : constant Sym_Ptr := Outside_Type (Declared_Type (Sym));
      Prologue : Lists.List;
      Failed : Boolean := False;

      type Aggregate_Op is record
         Op, Owner : Sym_Ptr;
      end record;

      function Get_Op (Aspect : String) return Aggregate_Op is
      begin
         return Result : Aggregate_Op do
            Find_Aggregate_Op (Whole_Type, Aspect, Result.Op, Result.Owner);
         end return;
      end Get_Op;

      Empty_Op    : constant Aggregate_Op := Get_Op ("Empty");
      Unnamed_Op  : constant Aggregate_Op := Get_Op ("Add_Unnamed");
      Named_Op    : constant Aggregate_Op := Get_Op ("Add_Named");
      Create_Op   : constant Aggregate_Op := Get_Op ("New_Indexed");
      Assign_Op   : constant Aggregate_Op := Get_Op ("Assign_Indexed");

      Add_Op : Aggregate_Op;
      --  The one that is used for this aggregate
      Is_Indexed : Boolean := False;
      Key_Sym, Key_Base : Sym_Ptr := null;
      --  The subtype of the key parameter, and its unconstrained type

      procedure Fail (Message : String; Where : Optional_Tree) is
      --  Remember the first problem
      begin
         if not Failed then
            Failed := True;
            Problem := Strings.String_Lookup (Message);
            Place :=
              (if Is_Null (Where) then Pos else Find_Source_Pos (Where));
         end if;
      end Fail;

      function Type_Image return String is (Sym_Name (Whole_Type));

      ------------- Trees -------------

      function Fresh_Copy (OT : Optional_Tree) return Optional_Tree is
        (Instances.Deep_Copy (OT));
      --  Unlike Unresolved_Copy, this gives the scopes of conditional and
      --  quantified expressions in OT new regions, in which the parameters of
      --  the loops made here are visible.

      function Number (N : Natural) return Optional_Tree is
         Image : constant String := N'Image;
      begin
         return Id (Image (Image'First + 1 .. Image'Last), Pos);
      end Number;

      function Mark (Sym : Sym_Ptr) return Optional_Tree is
        (Reference_To (Sym, From, Pos));

      function Class_Mark (Sym : Sym_Ptr; Is_Class_Wide : Boolean)
        return Optional_Tree is
        (if Is_Class_Wide
         then Qualifier.Qualify
           (Qualifiers => (Qualifier.Is_Polymorphic => True, others => False),
            Operand => Mark (Sym))
         else Mark (Sym));

      function Convert (Target : Sym_Ptr; Value : Optional_Tree)
        return Optional_Tree is
        (Invocation.Make
           (Kind => Invocation.General_Invocation,
            Prefix => Mark (Target),
            Operands => Lists.Make ((1 => Value)),
            Source_Pos => Pos));

      function Attribute (Name : String; Value : Optional_Tree)
        return Optional_Tree is
      --  Return a call of 'Pos or 'Val for the type of the key
        (Call
           (Property.Make
              (Operand => Mark (Key_Base),
               Property_Id => Id (Name, Pos), Source_Pos => Pos),
            Lists.Make ((1 => Value)), Pos));

      function Actual (Op : Sym_Ptr; N : Positive; Value : Optional_Tree)
        return Optional_Tree is
      --  Return Value, qualified with the type of parameter N.  This is
      --  needed to choose the right one of several operations.
         Its_Type : constant Optional_Tree := Param_Type_Of (Op, N);
         Its_Sym : constant Sym_Ptr := Param_Subtype (Op, N);
      begin
         return
           (if Its_Sym = null then Fresh_Copy (Value)
            else Qualified
              (Class_Mark
                 (Its_Sym,
                  Qualifier.Qualifiers (Its_Type) (Qualifier.Is_Polymorphic)),
               Fresh_Copy (Value), Find_Source_Pos (Value)));
      end Actual;

      function Add_Call (Key, Value : Optional_Tree) return Optional_Tree is
      --  Return a call of Add_Op.  Key is null for Add_Unnamed.
         Object : constant Optional_Tree :=
           (if Add_Op.Owner = Whole_Type
              or else Are_Same_Type (Add_Op.Owner, Whole_Type)
            then Id (Object_Name, Pos)
            else Convert (Add_Op.Owner, Id (Object_Name, Pos)));
         Func : constant Optional_Tree :=
           Reference_To (Add_Op.Op, From, Find_Source_Pos (Value));
      begin
         return Call
           (Func,
            (if Is_Null (Key)
             then Lists.Make ((Object, Actual (Add_Op.Op, 2, Value)))
             else Lists.Make
               ((Object, Actual (Add_Op.Op, 2, Key),
                 Actual (Add_Op.Op, 3, Value)))),
            Find_Source_Pos (Value));
      end Add_Call;

      function Initial_Value (Op : Aggregate_Op; Args : Lists.List)
        return Optional_Tree is
         Value : constant Optional_Tree := Qualified
           (Mark (Op.Owner), Call (Reference_To (Op.Op, From, Pos), Args, Pos),
            Pos);
      begin
         return
           (if Are_Same_Type (Op.Owner, Whole_Type) then Value
            else Convert (Whole_Type, Value));
      end Initial_Value;

      Num_Constants : Natural := 0;

      function New_Constant (Its_Type : Sym_Ptr; Value : Optional_Tree)
        return Optional_Tree is
      --  Append the declaration of a constant, and return its name
         Image : constant String := Num_Constants'Image;
         Name : constant String :=
           "B@" & Image (Image'First + 1 .. Image'Last);
      begin
         Num_Constants := Num_Constants + 1;
         Lists.Append (Prologue, Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Ptr_Of (Id (Name, Pos)).all),
            Is_Var => False,
            Is_Const => True,
            Is_Ref => False,
            Is_Optional => False,
            Obj_Type => Mark (Its_Type),
            Obj_Value => Fresh_Copy (Value)));
         return Id (Name, Pos);
      end New_Constant;

      ------------- Associations -------------

      type Choice is record
         Low, High : Optional_Tree;   --  Low = High for a single value
         Is_Range  : Boolean;
      end record;

      package Choice_Vectors is new Ada.Containers.Vectors (Positive, Choice);

      type Association is record
         Choices : Choice_Vectors.Vector;
         Loop_Tree : Optional_Tree;   --  For an iterated association
         Is_Discrete : Boolean := False;   --  A loop over a discrete range
         Key, Value : Optional_Tree;
         --  Key is an expression after "use", or null
      end record;

      package Association_Vectors is new
        Ada.Containers.Vectors (Positive, Association);

      Assocs : Association_Vectors.Vector;
      Num_Positional : Natural := 0;
      Has_Choices, Has_Use, Has_Discrete : Boolean := False;

      function Iterator_Of (Loop_Tree : Optional_Tree) return Optional_Tree is
        (Lists.Nth_Element
           (For_Loop_Construct.Tree (Tree_Ptr_Of (Loop_Tree).all).Iterators,
            1));

      function Range_Of (OT : Optional_Tree; Sym : Sym_Ptr)
        return Choice is
      --  Return the bounds of an interval or subtype
      begin
         if Is_Interval (OT) then
            declare
               Bounds : constant Optional_Tree := Without_Integer (OT);
            begin
               return
                 (Binary.Tree (Tree_Ptr_Of (Bounds).all).Left_Operand,
                  Binary.Tree (Tree_Ptr_Of (Bounds).all).Right_Operand, True);
            end;
         else
            return (Bound_Or_Base (Sym, "First", From, Pos),
                    Bound_Or_Base (Sym, "Last", From, Pos), True);
         end if;
      end Range_Of;

      procedure Get_Choices
        (OT : Optional_Tree; Choices : in out Choice_Vectors.Vector) is
         Sym : Sym_Ptr;
      begin
         if Tree_Ptr_Of (OT).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (OT).all).Operator =
             Binary.Combine_Op
         then
            Get_Choices
              (Binary.Tree (Tree_Ptr_Of (OT).all).Left_Operand, Choices);
            Get_Choices
              (Binary.Tree (Tree_Ptr_Of (OT).all).Right_Operand, Choices);
         elsif Is_Box (OT) then
            Fail ("""others"" is not permitted in an aggregate of type "
                  & Type_Image, OT);
         else
            Sym := Type_Symbol (OT, From);
            Choices.Append
              (if Sym /= null or else Is_Interval (OT)
               then Range_Of (OT, Sym)
               else (OT, OT, False));
         end if;
      end Get_Choices;

      procedure Get_Associations is
      begin
         for I in 1 .. Lists.Length (Items) loop
            declare
               Item : constant Optional_Tree := Lists.Nth_Element (Items, I);
               Next : Association;
               use type Iterator.Iterator_Kind_Enum;
            begin
               if Is_Null (Item) then
                  Failed := True;   --  A syntax error
                  return;
               elsif Tree_Ptr_Of (Item).all in Reference.Tree then
                  Next.Value := Reference.Tree
                    (Tree_Ptr_Of (Item).all).Referent;
                  Get_Choices
                    (Reference.Tree (Tree_Ptr_Of (Item).all).Key,
                     Next.Choices);
                  Has_Choices := True;
               elsif Tree_Ptr_Of (Item).all in For_Loop_Construct.Tree then
                  Next.Loop_Tree := Item;
                  Next.Value :=
                    For_Loop_Construct.Tree (Tree_Ptr_Of (Item).all).Loop_Body;
                  if Tree_Ptr_Of (Next.Value).all in Reference.Tree then
                     Next.Key :=
                       Reference.Tree (Tree_Ptr_Of (Next.Value).all).Key;
                     Next.Value :=
                       Reference.Tree (Tree_Ptr_Of (Next.Value).all).Referent;
                     Has_Use := True;
                  end if;
                  declare
                     Iter : Iterator.Tree renames Iterator.Tree
                       (Tree_Ptr_Of (Iterator_Of (Item)).all);
                  begin
                     Next.Is_Discrete := Iter.Kind /= Iterator.Each_Value
                       and then
                         (Not_Null (Iter.Obj_Type)
                          or else Is_Interval (Iter.Obj_Value)
                          or else Type_Symbol (Iter.Obj_Value, From) /= null);
                  end;
                  if Next.Is_Discrete then
                     Has_Discrete := True;
                  end if;
               else
                  Next.Value := Item;
                  Num_Positional := Num_Positional + 1;
                  if Is_Interval (Item) then
                     Fail ("A range is not permitted as an element", Item);
                  end if;
               end if;
               Assocs.Append (Next);
            end;
         end loop;
         if Num_Positional /= 0
           and then Num_Positional /= Natural (Assocs.Length)
         then
            Fail ("An aggregate cannot have both positional and named "
                  & "associations", Null_Optional_Tree);
         end if;
      end Get_Associations;

      procedure Choose_Operation is
      --  Set Add_Op and Is_Indexed, and check that the operation fits
      begin
         if Num_Positional > 0 then
            Is_Indexed := Unnamed_Op.Op = null and then Assign_Op.Op /= null;
            Add_Op := (if Is_Indexed then Assign_Op else Unnamed_Op);
            if Add_Op.Op = null then
               Fail ("A positional aggregate is not permitted, since "
                     & Type_Image
                     & " has neither Add_Unnamed nor Assign_Indexed",
                     Null_Optional_Tree);
            end if;
         else
            Is_Indexed := Assign_Op.Op /= null
              and then (Unnamed_Op.Op = null or else Has_Choices
                        or else Has_Discrete);
            Add_Op :=
              (if Is_Indexed then Assign_Op
               elsif Has_Choices or else Has_Use then Named_Op
               elsif Unnamed_Op.Op /= null then Unnamed_Op
               else Named_Op);
            if Add_Op.Op = null then
               Fail ((if Has_Choices then "Keys are" else """use"" is")
                     & " not permitted, since " & Type_Image
                     & " has no Add_Named"
                     & (if Has_Choices then " or Assign_Indexed" else ""),
                     Null_Optional_Tree);
            end if;
         end if;
         for Assoc of Assocs loop
            if Is_Indexed and then Not_Null (Assoc.Loop_Tree) then
               if not Assoc.Is_Discrete then
                  Fail ("Only a loop parameter with a range is permitted in "
                        & "an indexed aggregate", Assoc.Loop_Tree);
               elsif Not_Null (Assoc.Key) then
                  Fail ("""use"" is not permitted in an indexed aggregate",
                        Assoc.Key);
               elsif Not_Null (For_Loop_Construct.Tree
                 (Tree_Ptr_Of (Assoc.Loop_Tree).all).Filter)
               then
                  Fail ("A filter is not permitted in an indexed aggregate",
                        Assoc.Loop_Tree);
               end if;
            end if;
            if Is_Box (Assoc.Value)
              and then (not Is_Indexed or else Not_Null (Assoc.Loop_Tree)
                        or else Num_Positional > 0)
            then
               Fail ("""<>"" is permitted only after ""=>"" in an indexed "
                     & "aggregate", Null_Optional_Tree);
            end if;
         end loop;
         if Add_Op.Op /= null and then Add_Op.Op /= Unnamed_Op.Op then
            Key_Sym := Param_Subtype (Add_Op.Op, 2);
            if Is_Signed_Integer (Key_Sym)
              or else (Key_Sym /= null and then Is_Scalar (Key_Sym))
            then
               Key_Base := Base_Subtype (Key_Sym);
               if Key_Base = null then
                  Key_Base := Declared_Type (Key_Sym);
               end if;
            else
               for Assoc of Assocs loop
                  if (for some C of Assoc.Choices => C.Is_Range) then
                     Fail ("A range is not permitted, since the type of the "
                           & "key is not discrete", Null_Optional_Tree);
                  end if;
               end loop;
            end if;
         end if;
      end Choose_Operation;

      ------------- Bounds and the number of elements -------------

      function Discrete_Range (Assoc : Association) return Choice is
      --  Return the bounds of the loop of Assoc
         Iter : Iterator.Tree renames Iterator.Tree
           (Tree_Ptr_Of (Iterator_Of (Assoc.Loop_Tree)).all);
      begin
         return
           (if Is_Null (Iter.Obj_Value)
            then Range_Of (Iter.Obj_Type, Type_Symbol (Iter.Obj_Type, From))
            else Range_Of
              (Iter.Obj_Value, Type_Symbol (Iter.Obj_Value, From)));
      end Discrete_Range;

      procedure Set_Discrete_Range
        (Assoc : in out Association; Its_Type : Sym_Ptr; To : Choice) is
      --  Replace the range of the loop of Assoc
         Copy : constant Optional_Tree := Fresh_Copy (Assoc.Loop_Tree);
         Iter : Iterator.Tree renames Iterator.Tree
           (Tree_Ptr_Of (Iterator_Of (Copy)).all);
      begin
         if Is_Null (Iter.Obj_Type) then
            Iter.Obj_Type := Mark (Its_Type);
         end if;
         Iter.Obj_Value := Interval (To.Low, To.High, Pos);
         Assoc.Loop_Tree := Copy;
      end Set_Discrete_Range;

      function Loop_Type (Assoc : Association) return Sym_Ptr is
      --  Return the type of the loop parameter, or null if it is not known
      --  at this point
         Iter : Iterator.Tree renames Iterator.Tree
           (Tree_Ptr_Of (Iterator_Of (Assoc.Loop_Tree)).all);
         Result : Sym_Ptr;
      begin
         if Not_Null (Iter.Obj_Type) then
            Result := Type_Symbol (Iter.Obj_Type, From);
         elsif Not_Null (Iter.Obj_Value)
           and then not Is_Interval (Iter.Obj_Value)
         then
            Result := Type_Symbol (Iter.Obj_Value, From);
         elsif Key_Base /= null and then Is_Null (Assoc.Key) then
            return Key_Base;
         else
            declare
               T : Binary.Tree renames
                 Binary.Tree (Tree_Ptr_Of (Iter.Obj_Value).all);
            begin
               Result := Extended_Type (T.Left_Operand, From);
               if Result = null then
                  Result := Extended_Type (T.Right_Operand, From);
               end if;
               if Result = null
                 and then Is_Integer_Literal (T.Left_Operand)
                 and then Is_Integer_Literal (T.Right_Operand)
               then
                  --  RM 3.6 (18)
                  Result := Type_Symbol
                    (Selection.Make
                       (Prefix => Id ("Standard", Pos),
                        Selector => Id ("Integer", Pos)), From);
               end if;
            end;
         end if;
         if Result /= null and then Base_Subtype (Result) /= null then
            return Base_Subtype (Result);
         end if;
         return Result;
      end Loop_Type;

      procedure Get_Static_Range
        (Bounds : Choice; Its_Type : Sym_Ptr;
         Low, High : out Static_Integer; Known : out Boolean) is
      begin
         High := 0;
         Get_Position (Bounds.Low, Its_Type, From, Low, Known);
         if Known then
            Get_Position (Bounds.High, Its_Type, From, High, Known);
         end if;
      end Get_Static_Range;

      procedure Freeze (Bounds : in out Choice; Its_Type : Sym_Ptr) is
      --  Put the bounds in constants, so that they are evaluated only once
      begin
         Bounds.Low := New_Constant (Its_Type, Bounds.Low);
         Bounds.High :=
           (if Bounds.Is_Range then New_Constant (Its_Type, Bounds.High)
            else Bounds.Low);
      end Freeze;

      procedure Get_Count (Count : out Optional_Tree) is
      --  Set Count to an expression for the number of elements, or to a null
      --  tree if it is not known.
         Static_Part : Static_Integer := 0;
         Low, High : Static_Integer;
         Known : Boolean;

         procedure Add_Length (Bounds : Choice; Its_Type : Sym_Ptr) is
            function Position_Of (Value : Optional_Tree)
              return Optional_Tree is
              (Call
                 (Property.Make
                    (Operand => Mark (Its_Type),
                     Property_Id => Id ("@Pos", Pos), Source_Pos => Pos),
                  Lists.Make ((1 => Value)), Pos));
            Length : constant Optional_Tree := Conditional.Make
              (Kind => Conditional.If_Expr,
               Source_Pos => Pos,
               Cond => Binary.Make
                 (Binary.GEQ_Op, Position_Of (Fresh_Copy (Bounds.High)),
                  Position_Of (Fresh_Copy (Bounds.Low)),
                  Source_Pos => Pos),
               Then_Part => Binary.Make
                 (Binary.Plus_Op,
                  Binary.Make
                    (Binary.Minus_Op,
                     Position_Of (Fresh_Copy (Bounds.High)),
                     Position_Of (Fresh_Copy (Bounds.Low)),
                     Source_Pos => Pos),
                  Number (1), Source_Pos => Pos),
               Else_Part => Number (0));
         begin
            Count :=
              (if Is_Null (Count) then Length
               else Binary.Make
                 (Binary.Plus_Op, Count, Length, Source_Pos => Pos));
         end Add_Length;
      begin
         Count := Null_Optional_Tree;
         if (for some Assoc of Assocs => Not_Null (Assoc.Loop_Tree)
               and then
                 (not Assoc.Is_Discrete
                  or else Not_Null (For_Loop_Construct.Tree
                    (Tree_Ptr_Of (Assoc.Loop_Tree).all).Filter)
                  or else Loop_Type (Assoc) = null))
         then
            return;
         end if;
         for Assoc of Assocs loop
            if Not_Null (Assoc.Loop_Tree) then
               declare
                  Bounds : Choice := Discrete_Range (Assoc);
                  Its_Type : constant Sym_Ptr := Loop_Type (Assoc);
               begin
                  Get_Static_Range (Bounds, Its_Type, Low, High, Known);
                  if Known then
                     Static_Part := Static_Part +
                       Static_Integer'Max (0, High - Low + 1);
                  else
                     Freeze (Bounds, Its_Type);
                     Set_Discrete_Range (Assoc, Its_Type, Bounds);
                     Add_Length (Bounds, Its_Type);
                  end if;
               end;
            elsif Assoc.Choices.Is_Empty then
               Static_Part := Static_Part + 1;
            else
               for Next of Assoc.Choices loop
                  if not Next.Is_Range then
                     Static_Part := Static_Part + 1;
                  else
                     Get_Static_Range (Next, Key_Base, Low, High, Known);
                     if Known then
                        Static_Part := Static_Part +
                          Static_Integer'Max (0, High - Low + 1);
                     else
                        Freeze (Next, Key_Base);
                        Add_Length (Next, Key_Base);
                     end if;
                  end if;
               end loop;
            end if;
         end loop;
         Static_Part := Static_Integer'Min (Static_Part, 2 ** 31 - 1);
         Count :=
           (if Is_Null (Count) then Number (Natural (Static_Part))
            elsif Static_Part = 0 then Count
            else Binary.Make
              (Binary.Plus_Op, Count, Number (Natural (Static_Part)),
               Source_Pos => Pos));
      end Get_Count;

      procedure Get_Indexed_Bounds (Low, High : out Optional_Tree) is
      --  Determine the parameters of New_Indexed, RM 4.3.5 (29/5 to 34/5)
         All_Known : Boolean := True;
         Covered : Value_Set;

         procedure Cover (Bounds : Choice; Its_Type : Sym_Ptr) is
            Next : Value_Range;
            Known : Boolean;
         begin
            Get_Static_Range (Bounds, Its_Type, Next.Low, Next.High, Known);
            if not Known or else Next.Low > Next.High then
               All_Known := False;
            else
               Covered.Append (Next);
            end if;
         end Cover;

         First, Last, Total : Static_Integer;
      begin
         Low := Null_Optional_Tree;
         High := Null_Optional_Tree;
         if Num_Positional > 0 then
            Low := New_Constant
              (Key_Base, Bound_Or_Base (Key_Sym, "First", From, Pos));
            High := Attribute
              ("@Val",
               Binary.Make
                 (Binary.Plus_Op, Attribute ("@Pos", Copy_Tree (Low)),
                  Number (Num_Positional - 1), Source_Pos => Pos));
            return;
         end if;

         if Natural (Assocs.Length) = 1
           and then
             (Not_Null (Assocs (1).Loop_Tree)
              or else Natural (Assocs (1).Choices.Length) = 1)
         then
            declare
               Assoc : Association renames Assocs (1);
               Bounds : Choice :=
                 (if Not_Null (Assoc.Loop_Tree) then Discrete_Range (Assoc)
                  else Assoc.Choices (1));
            begin
               Freeze (Bounds, Key_Base);
               if Not_Null (Assoc.Loop_Tree) then
                  Set_Discrete_Range (Assoc, Key_Base, Bounds);
               else
                  Assoc.Choices (1) := Bounds;
               end if;
               Low := Bounds.Low;
               High := Bounds.High;
               return;
            end;
         end if;

         for Assoc of Assocs loop
            if Not_Null (Assoc.Loop_Tree) then
               Cover (Discrete_Range (Assoc), Key_Base);
            else
               for Next of Assoc.Choices loop
                  Cover (Next, Key_Base);
               end loop;
            end if;
         end loop;
         if not All_Known then
            Fail ("The keys of an indexed aggregate with several choices "
                  & "must be static", Null_Optional_Tree);
            return;
         end if;
         First := Covered (1).Low;
         Last := Covered (1).High;
         Total := 0;
         for I in 1 .. Covered.Last_Index loop
            First := Static_Integer'Min (First, Covered (I).Low);
            Last := Static_Integer'Max (Last, Covered (I).High);
            Total := Total + Covered (I).High - Covered (I).Low + 1;
            for J in 1 .. I - 1 loop
               if Covered (I).Low <= Covered (J).High
                 and then Covered (J).Low <= Covered (I).High
               then
                  Fail ("A key of an indexed aggregate is given twice",
                        Null_Optional_Tree);
               end if;
            end loop;
         end loop;
         if Total /= Last - First + 1 then
            Fail ("The keys of an indexed aggregate must be a contiguous "
                  & "range", Null_Optional_Tree);
         end if;
         Low := Static_Literal (First, Key_Base, From, Pos);
         High := Static_Literal (Last, Key_Base, From, Pos);
      end Get_Indexed_Bounds;

      ------------- Statements -------------

      function Make_Loop (Iter, Filter, Statement : Optional_Tree)
        return Optional_Tree is
         Result : constant Optional_Tree := For_Loop_Construct.Make
           (Source_Pos => Pos,
            Kind => For_Loop_Construct.For_Loop_Statement,
            Iterators => Lists.Make ((1 => Iter)),
            Filter => Lists.Empty_List,
            Loop_Body => Statement,
            Direction => Strings.Null_U_String,
            End_With_Values => Null_Optional_Tree,
            Check_Label => False,
            Label => Null_Optional_Tree);
      begin
         For_Loop_Construct.Tree (Tree_Ptr_Of (Result).all).Filter := Filter;
         return Result;
      end Make_Loop;

      procedure Add_Elements (Assoc : Association; Index : Positive) is
      --  Append the statements for Assoc
      begin
         if Not_Null (Assoc.Loop_Tree) then
            declare
               Copy : constant Optional_Tree :=
                 Fresh_Copy (Assoc.Loop_Tree);
               T : For_Loop_Construct.Tree renames
                 For_Loop_Construct.Tree (Tree_Ptr_Of (Copy).all);
               Param : constant Optional_Tree := Iterator.Tree
                 (Tree_Ptr_Of (Iterator_Of (Copy)).all).Name;
            begin
               Lists.Append (Prologue, Make_Loop
                 (Iterator_Of (Copy), T.Filter,
                  Add_Call
                    ((if Add_Op.Op = Unnamed_Op.Op then Null_Optional_Tree
                      elsif Not_Null (Assoc.Key) then Assoc.Key
                      else Param), Assoc.Value)));
            end;
         elsif Assoc.Choices.Is_Empty then
            Lists.Append (Prologue, Add_Call
              ((if Is_Indexed
                then Attribute
                  ("@Val",
                   Binary.Make
                     (Binary.Plus_Op, Attribute ("@Pos", Id ("B@0", Pos)),
                      Number (Index - 1), Source_Pos => Pos))
                else Null_Optional_Tree), Assoc.Value));
         elsif not Is_Box (Assoc.Value) then
            for Next of Assoc.Choices loop
               if Next.Is_Range then
                  declare
                     Iter : constant Optional_Tree := Iterator.Make
                       (Kind => Iterator.Set_Iterator,
                        Name => Id ("K@", Pos),
                        Is_Ref => False,
                        Obj_Type => Mark (Key_Base),
                        Obj_Value => Interval
                          (Qualified (Mark (Key_Base),
                             Fresh_Copy (Next.Low), Pos),
                           Fresh_Copy (Next.High), Pos));
                  begin
                     Iterator.Add_Direction
                       (Iter, For_Loop_Construct.Forward_Str);
                     Lists.Append (Prologue, Make_Loop
                       (Iter, Null_Optional_Tree,
                        Add_Call (Id ("K@", Pos), Assoc.Value)));
                  end;
               else
                  Lists.Append (Prologue, Add_Call (Next.Low, Assoc.Value));
               end if;
            end loop;
         end if;
      end Add_Elements;

      Args : Lists.List;
   begin  --  Expand_Container_Aggregate
      Result := Null_Optional_Tree;
      Problem := Strings.Null_U_String;
      Place := Pos;

      Get_Associations;
      if not Assocs.Is_Empty and then not Failed then
         Choose_Operation;
      end if;
      if not Is_Indexed and then Empty_Op.Op = null then
         Fail ("The aspect Aggregate of " & Type_Image
               & " names no suitable function for Empty", Null_Optional_Tree);
      elsif Is_Indexed and then (Create_Op.Op = null or else Key_Base = null)
      then
         Fail ("The aspect Aggregate of " & Type_Image
               & " names no suitable function for New_Indexed",
               Null_Optional_Tree);
      end if;
      if Failed then
         return;
      end if;

      if Is_Indexed then
         declare
            Low, High : Optional_Tree;
         begin
            Get_Indexed_Bounds (Low, High);
            if Failed then
               return;
            end if;
            Args := Lists.Make
              ((Fresh_Copy (Low), Fresh_Copy (High)));
         end;
      elsif Lists.Length (Operation.Tree
        (Tree_Ptr_Of (Empty_Op.Op.Definition).all).Operation_Inputs) = 1
      then
         declare
            Count : Optional_Tree;
         begin
            Get_Count (Count);
            if Is_Null (Count) and then Is_Null
              (Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element (Operation.Tree
                 (Tree_Ptr_Of (Empty_Op.Op.Definition).all)
                    .Operation_Inputs, 1)).all).Param_Default)
            then
               Count := Number (0);
            end if;
            if Not_Null (Count) then
               Args := Lists.Make
                 ((1 => Convert
                    (Param_Subtype (Empty_Op.Op, 1),
                     Qualified
                       (Selection.Make
                          (Prefix => Id ("Standard", Pos),
                           Selector => Id ("Integer", Pos)), Count, Pos))));
            end if;
         end;
      end if;

      Lists.Append (Prologue, Obj_Decl.Make
        (Name => Identifier.Tree (Tree_Ptr_Of (Id (Object_Name, Pos)).all),
         Is_Var => True,
         Is_Const => False,
         Is_Ref => False,
         Is_Optional => False,
         Obj_Type => Mark (Whole_Type),
         Obj_Value => Initial_Value
           ((if Is_Indexed then Create_Op else Empty_Op), Args)));

      for I in 1 .. Assocs.Last_Index loop
         Add_Elements (Assocs (I), I);
      end loop;

      Result := For_Loop_Construct.Make_Declare
        (Prologue => Prologue,
         Value =>
           (if Is_Class_Wide
            then Call
              (Class_Mark (Whole_Type, True),
               Lists.Make ((1 => Id (Object_Name, Pos))), Pos)
            else Id (Object_Name, Pos)),
         Source_Pos => Pos);
      --  RM 4.3.5 (54/6) wants a class-wide aggregate to get its tag from the
      --  context, as for the call of a function.  That is not supported for
      --  functions either, so it always has the tag of the specific type.
   end Expand_Container_Aggregate;

   ---------------------------
   -- Reduction expressions --
   ---------------------------

   type Reduction_Parts is record
      Prefix, Reducer, Initial_Value : Optional_Tree;
   end record;

   function Get_Reduction_Parts (Attribute : Optional_Tree)
     return Reduction_Parts is
   --  Return the parts of X'Reduce (R, I).  Those that are missing are null.
      T : Invocation.Tree renames
        Invocation.Tree (Tree_Ptr_Of (Attribute).all);
      Result : Reduction_Parts;
   begin
      Result.Prefix := Property.Tree (Tree_Ptr_Of (T.Prefix).all).Operand;
      for I in 1 .. Lists.Length (T.Operands) loop
         declare
            Arg : constant Optional_Tree := Lists.Nth_Element (T.Operands, I);
         begin
            if Is_Null (Arg) then
               null;
            elsif Tree_Ptr_Of (Arg).all in Reference.Tree then
               declare
                  Ref : Reference.Tree renames
                    Reference.Tree (Tree_Ptr_Of (Arg).all);
                  Name : constant String :=
                    (if Is_Null (Ref.Key) then ""
                     else Ada.Characters.Handling.To_Lower
                            (Subtree_Image (Ref.Key)));
               begin
                  --  AI22-0081-1
                  if Name = "reducer" then
                     Result.Reducer := Ref.Referent;
                  elsif Name = "initial_value" then
                     Result.Initial_Value := Ref.Referent;
                  end if;
               end;
            elsif I = 1 then
               Result.Reducer := Arg;
            elsif I = 2 then
               Result.Initial_Value := Arg;
            end if;
         end;
      end loop;
      return Result;
   end Get_Reduction_Parts;

   function Is_Value_Sequence (Prefix : Optional_Tree) return Boolean is
   --  Return True for [for ... => E]
     (Tree_Ptr_Of (Prefix).all in Invocation.Tree
      and then Invocation."="
        (Invocation.Tree (Tree_Ptr_Of (Prefix).all).Kind,
         Invocation.Container_Aggregate));

   function Has_Reducer_Profile (Op : Sym_Ptr) return Boolean is
   --  Return True for a function (A : T; V : V_Type) return T or a procedure
   --  (A : in out T; V : in V_Type), RM 4.5.10 (11/5 to 13/6)
      Def : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Op.Definition).all);

      function Is_Updated (N : Positive) return Boolean is
         Param : constant Optional_Tree :=
           Lists.Nth_Element (Def.Operation_Inputs, N);
      begin
         return Not_Null (Param)
           and then Tree_Ptr_Of (Param).all in Param_Decl.Tree
           and then Param_Decl.Param_Is_Var
             (Param_Decl.Tree (Tree_Ptr_Of (Param).all).Kind);
      end Is_Updated;
   begin
      return Lists.Length (Def.Operation_Inputs) = 2
        and then not Is_Updated (2)
        and then
          (if Lists.Is_Empty (Def.Operation_Outputs) then Is_Updated (1)
           else not Is_Updated (1)
             and then
               (Result_Type (Op) = null
                or else Have_Same_Type
                  (Result_Type (Op), Param_Subtype (Op, 1))));
   end Has_Reducer_Profile;

   function Statically_Match (Left, Right : Sym_Ptr) return Boolean is
   --  Return False if two subtypes are known not to match statically
   --  (RM 4.9.1)
   begin
      if Left = Right or else Left = null or else Right = null then
         return True;
      elsif not Have_Same_Type (Left, Right)
        or else Has_Predicate (Left) /= Has_Predicate (Right)
      then
         return False;
      elsif not Is_Scalar (Left) then
         return True;
      end if;
      declare
         Left_Values : constant Static_Subtype := Static_Values (Left);
         Right_Values : constant Static_Subtype := Static_Values (Right);
      begin
         return Left_Values.Is_Known = Right_Values.Is_Known
           and then
             (not Left_Values.Is_Known
              or else Value_Ranges."=" (Left_Values.Values, Right_Values.Values));
      end;
   end Statically_Match;

   procedure Visit_Reducers
     (Reducer : Optional_Tree; From : Region_Ptr;
      Action : not null access procedure
        (Op : Sym_Ptr; Is_Procedure : Boolean; Done : in out Boolean))
   is
   --  Call Action for each subprogram that Reducer might denote, if it has
   --  the profile of a reducer.  Reducer is the name of a subprogram.
      Is_Selected : constant Boolean :=
        Tree_Ptr_Of (Reducer).all not in Identifier.Tree;
      Next : Sym_Ptr := Name_Symbol (Reducer, From);
      Done : Boolean := False;
   begin
      while Next /= null and then not Done loop
         if Next.Kind = Operation_Sym_Kind
           and then Not_Null (Next.Definition)
           and then Tree_Ptr_Of (Next.Definition).all in Operation.Tree
           and then Has_Reducer_Profile (Next)
         then
            Action
              (Next,
               Lists.Is_Empty (Operation.Tree
                 (Tree_Ptr_Of (Next.Definition).all).Operation_Outputs),
               Done);
         end if;
         Next :=
           (if Is_Selected then Next_Homonym_In_Region (Next)
            else Next_Homonym_In_Region_Chain
              (Next, Origin_Of_Lookup
                 (From, Identifier.Tree (Tree_Ptr_Of (Reducer).all).Str)));
      end loop;
   end Visit_Reducers;

   function Element_Type (Prefix : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Return the type of the elements of an array or container, or null if it
   --  cannot be told
      Its_Type : Sym_Ptr := Extended_Type (Prefix, From);
   begin
      if Its_Type = null then
         return null;
      elsif Is_Array (Its_Type) then
         while Find (Its_Type, "Row") /= null loop
            Its_Type := Find (Its_Type, "Row");
         end loop;
         return Find (Its_Type, "Comp");
      else
         return Inherited (Its_Type, "Iterator_Element");
      end if;
   end Element_Type;

   function Reduction_Problem
     (Attribute : Optional_Tree; From : Region_Ptr) return String
   is
      T : Invocation.Tree renames
        Invocation.Tree (Tree_Ptr_Of (Attribute).all);
      Parts : constant Reduction_Parts := Get_Reduction_Parts (Attribute);
      Sym : Sym_Ptr;
      Found : Boolean := False;

      procedure Note_Reducer
        (Op : Sym_Ptr; Is_Procedure : Boolean; Done : in out Boolean) is
         pragma Unreferenced (Op, Is_Procedure);
      begin
         Found := True;
         Done := True;
      end Note_Reducer;

      function Prefix_Problem (Prefix : Optional_Tree) return String is
        (if Extended_Type (Prefix, From) /= null
           and then Element_Type (Prefix, From) = null
         then Subtree_Image (Prefix)
           & " is not an array or an iterable container"
         else "");

      function Sequence_Problem return String is
      --  Check a value sequence, RM 4.5.10 (7/5)
         Items : constant Lists.List := Invocation.Tree
           (Tree_Ptr_Of (Parts.Prefix).all).Operands;
         Item : constant Optional_Tree :=
           (if Lists.Length (Items) = 1 then Lists.Nth_Element (Items, 1)
            else Null_Optional_Tree);
      begin
         if Is_Null (Item)
           or else Tree_Ptr_Of (Item).all not in For_Loop_Construct.Tree
         then
            return "A value sequence must have exactly one iterator";
         end if;
         declare
            Seq : For_Loop_Construct.Tree renames
              For_Loop_Construct.Tree (Tree_Ptr_Of (Item).all);
            Iter : constant Optional_Tree :=
              Lists.Nth_Element (Seq.Iterators, 1);
         begin
            return
              (if Not_Null (Seq.Loop_Body)
                 and then Tree_Ptr_Of (Seq.Loop_Body).all in Reference.Tree
               then """use"" is not permitted in a value sequence"
               elsif Not_Null (Iter)
                 and then Tree_Ptr_Of (Iter).all in Iterator.Tree
                 and then Strings."="
                   (Iterator.Tree (Tree_Ptr_Of (Iter).all).Direction,
                    For_Loop_Construct.Reverse_Str)
               then """reverse"" is not permitted in a value sequence"
               elsif Not_Null (Iter)
                 and then Tree_Ptr_Of (Iter).all in Iterator.Tree
                 and then Subtree_Image
                   (Iterator.Tree (Tree_Ptr_Of (Iter).all).Name) = "E@1"
               then Prefix_Problem  --  Made for X'Parallel_Reduce
                 (Iterator.Tree (Tree_Ptr_Of (Iter).all).Obj_Value)
               else "");
         end;
      end Sequence_Problem;
   begin
      if Lists.Length (T.Operands) /= 2 or else Is_Null (Parts.Reducer)
        or else Is_Null (Parts.Initial_Value)
      then
         return "A reduction needs two parameters, Reducer and Initial_Value";
      elsif Is_Value_Sequence (Parts.Prefix) then
         if Sequence_Problem /= "" then
            return Sequence_Problem;
         end if;
      elsif Prefix_Problem (Parts.Prefix) /= "" then
         return Prefix_Problem (Parts.Prefix);
      end if;

      if Tree_Ptr_Of (Parts.Reducer).all in Property.Tree then
         return "";
      elsif Tree_Ptr_Of (Parts.Reducer).all not in
        Identifier.Tree | Selection.Tree | Qualified_Name.Tree
      then
         return "The reducer must be the name of a subprogram";
      elsif Subtree_Image (Parts.Reducer) (1) = '"' then
         return "";
      end if;
      Sym := Name_Symbol (Parts.Reducer, From);
      if Sym = null then
         return "";
      elsif Sym.Kind /= Operation_Sym_Kind then
         return "The reducer must be the name of a subprogram, but "
           & Subtree_Image (Parts.Reducer) & " is not";
      end if;
      Visit_Reducers (Parts.Reducer, From, Note_Reducer'Access);
      return
        (if Found then ""
         else Subtree_Image (Parts.Reducer) & " cannot be a reducer.  It must "
           & "be a function with two parameters that returns the type of the "
           & "first one, or a procedure with the modes ""in out"" and ""in""");
   end Reduction_Problem;

   function Reduction_Types
     (Attribute : Optional_Tree; From : Region_Ptr) return Symbol_Array
   is
      Max_Types : constant := 10;
      Parts : constant Reduction_Parts := Get_Reduction_Parts (Attribute);
      Result : Symbol_Array (1 .. Max_Types);
      Last : Natural := 0;
      Pos : constant Position := Find_Source_Pos (Attribute);

      procedure Add (Sym : Sym_Ptr) is
      begin
         if Sym /= null and then Last < Max_Types
           and then not
             (for some I in 1 .. Last => Have_Same_Type (Result (I), Sym))
         then
            Last := Last + 1;
            Result (Last) := Sym;
         end if;
      end Add;

      procedure Add_First_Parameter
        (Op : Sym_Ptr; Is_Procedure : Boolean; Done : in out Boolean) is
         pragma Unreferenced (Is_Procedure, Done);
      begin
         Add (Param_Subtype (Op, 1));
      end Add_First_Parameter;

      procedure Add_Type_Of (Value : Optional_Tree) is
      --  Add what might be the type of an initial value, which can be an
      --  expression with operators
      begin
         if Is_Null (Value) or else Is_Integer_Literal (Value) then
            return;
         elsif Tree_Ptr_Of (Value).all in Unary.Tree then
            Add_Type_Of (Unary.Tree (Tree_Ptr_Of (Value).all).Operand);
         elsif Tree_Ptr_Of (Value).all in Binary.Tree then
            declare
               Op : Binary.Tree renames
                 Binary.Tree (Tree_Ptr_Of (Value).all);
            begin
               if Op.Operator in Binary.Equal_Op | Binary.NEQ_Op
                 | Binary.Less_Op | Binary.LEQ_Op | Binary.Greater_Op
                 | Binary.GEQ_Op
               then
                  Add (Type_Symbol
                    (Selection.Make
                       (Prefix => Id ("Standard", Pos),
                        Selector => Id ("Boolean", Pos)), From));
               else
                  Add_Type_Of (Op.Left_Operand);
                  Add_Type_Of (Op.Right_Operand);
               end if;
            end;
         else
            Add (Extended_Type (Value, From));
         end if;
      end Add_Type_Of;
   begin
      if Is_Null (Parts.Reducer) or else Is_Null (Parts.Initial_Value) then
         return Result (1 .. 0);
      elsif Tree_Ptr_Of (Parts.Reducer).all in Property.Tree then
         Add (Type_Symbol
           (Property.Tree (Tree_Ptr_Of (Parts.Reducer).all).Operand, From));
      else
         if Subtree_Image (Parts.Reducer) (1) = '"' then
            --  A predefined operator, perhaps
            if not Is_Value_Sequence (Parts.Prefix) then
               Add (Element_Type (Parts.Prefix, From));
            end if;
            Add_Type_Of (Parts.Initial_Value);
            if Last = 0 then
               Add (Type_Symbol (Standard_Integer (Pos), From));
            end if;
         end if;
         Visit_Reducers (Parts.Reducer, From, Add_First_Parameter'Access);
      end if;
      return Result (1 .. Last);
   end Reduction_Types;

   procedure Expand_Reduction
     (Sym : Sym_Ptr; Is_Class_Wide : Boolean; Attribute : Optional_Tree;
      From : Region_Ptr; Pos : Position;
      Result : out Optional_Tree;
      Problem : out Strings.U_String; Place : out Position)
   is
      Parts : constant Reduction_Parts := Get_Reduction_Parts (Attribute);
      Reducer : Optional_Tree renames Parts.Reducer;
      Its_Type : constant Sym_Ptr := Outside_Type (Sym);
      Prologue : Lists.List;

      Reducer_Op : Sym_Ptr := null;
      --  What Reducer denotes, if it has a parameter of the type Sym
      Has_Procedure, Is_Procedure : Boolean := False;
      Mark : Optional_Tree;
      --  The subtype of the accumulator

      function Fresh_Copy (OT : Optional_Tree) return Optional_Tree is
        (Instances.Deep_Copy (OT));

      procedure Fail (Message : String; Where : Optional_Tree) is
      begin
         Problem := Strings.String_Lookup (Message);
         Place := (if Is_Null (Where) then Pos else Find_Source_Pos (Where));
      end Fail;

      procedure Choose_Reducer
        (Op : Sym_Ptr; Is_Procedure : Boolean; Done : in out Boolean) is
      begin
         if Have_Same_Type (Param_Subtype (Op, 1), Its_Type) then
            Reducer_Op := Op;
            Expand_Reduction.Is_Procedure := Is_Procedure;
            Done := True;
         elsif Is_Procedure then
            Has_Procedure := True;
         end if;
      end Choose_Reducer;

      function Accumulator (Where : Position) return Optional_Tree is
        (Id ("A@1", Where));

      function Combine
        (Value : Optional_Tree; Into : Optional_Tree := Null_Optional_Tree)
         return Optional_Tree is
      --  Return a statement that adds Value to the accumulator, or to Into
         Where : constant Position := Find_Source_Pos (Reducer);
         Equiv : constant Optional_Tree := Call
           (Fresh_Copy (Reducer),
            Lists.Make
              (((if Is_Null (Into) then Accumulator (Where)
                 else Fresh_Copy (Into)), Value)), Where);
      begin
         return
           (if Is_Procedure then Equiv
            else Assign_Stmt.Make
              (Assign_Operator => Assign_Stmt.Assign_Op,
               LHS => (if Is_Null (Into) then Accumulator (Where)
                       else Fresh_Copy (Into)), RHS => Equiv));
      end Combine;

      function Make_Loop (Iter, Filter, Statement : Optional_Tree)
        return Optional_Tree is
         Result : constant Optional_Tree := For_Loop_Construct.Make
           (Source_Pos => Pos,
            Kind => For_Loop_Construct.For_Loop_Statement,
            Iterators => Lists.Make ((1 => Iter)),
            Filter => Lists.Empty_List,
            Loop_Body => Statement,
            Direction => Strings.Null_U_String,
            End_With_Values => Null_Optional_Tree,
            Check_Label => False,
            Label => Null_Optional_Tree);
      begin
         For_Loop_Construct.Tree (Tree_Ptr_Of (Result).all).Filter := Filter;
         return Result;
      end Make_Loop;

      procedure Declare_Object
        (Name : String; Mark, Value : Optional_Tree; Is_Var : Boolean) is
      begin
         Lists.Append (Prologue, Obj_Decl.Make
           (Name => Identifier.Tree (Tree_Ptr_Of (Id (Name, Pos)).all),
            Is_Var => Is_Var,
            Is_Const => not Is_Var,
            Is_Ref => False,
            Is_Optional => False,
            Obj_Type => Mark,
            Obj_Value => Value));
      end Declare_Object;

      procedure Declare_Prefix (Object : in out Optional_Tree) is
      --  If Object, the array or container of a loop, is a qualified
      --  expression, then replace it with the name of a constant
      begin
         if Not_Null (Object)
           and then Tree_Ptr_Of (Object).all in Invocation.Tree
           and then Invocation."="
             (Invocation.Tree (Tree_Ptr_Of (Object).all).Kind,
              Invocation.Class_Aggregate)
           and then Not_Null
             (Invocation.Tree (Tree_Ptr_Of (Object).all).Prefix)
         then
            Declare_Object
              ("P@1",
               Fresh_Copy (Invocation.Tree (Tree_Ptr_Of (Object).all).Prefix),
               Object, Is_Var => False);
            Object := Id ("P@1", Find_Source_Pos (Object));
         end if;
      end Declare_Prefix;

      function Is_Definite return Boolean is
      --  Return True if an array can have accumulators as components
        (not Is_Class_Wide
         and then not
           (Is_Array (Its_Type) and then Find
              ((if Reducer_Op = null then Its_Type
                else Param_Subtype (Reducer_Op, 1)), "First_1") = null)
         and then
           (not Has_Discriminants (Its_Type)
            or else Has_Default_Discriminants (Its_Type)));

      procedure Reduce_In_Parallel (T : in out For_Loop_Construct.Tree) is
      --  Append
      --
      --     N@1 : Integer := Max_Chunks (Chunk_Spec);
      --     T@1 : array (1 .. N@1) of Accum@1;
      --     U@1 : array (1 .. N@1) of Integer@1;
      --     for C@1 in 1 .. N@1 loop U@1 (C@1) := 0; end loop;
      --     parallel (C@1 in 1 .. N@1) for ... loop
      --        if U@1 (C@1) = 1 then T@1 (C@1) := Reducer (T@1 (C@1), E);
      --        else T@1 (C@1) := E; U@1 (C@1) := 1; end if;
      --     end loop;
      --     for C@1 in 1 .. N@1 loop
      --        if U@1 (C@1) = 1 then
      --           A@1 := Reducer (A@1, T@1 (C@1));
      --        end if;
      --     end loop;
      --
      --  The parser has made the declarations of T@1 and U@1, which are in
      --  T.Prologue.  Their names end with the source position, not with 1.
         Where : constant Position := Find_Source_Pos (Optional (T));

         Label : constant String :=
           Strings.To_String (Symbols.Label_At (Where, "@"));
         --  The end of the names in the declarations made by the parser
         New_Label : constant String :=
           Strings.To_String (Symbols.Generate_Unique_Label (Where, "@R"));
         --  What replaces it.  Types that are parameters of other types are
         --  sometimes compared by name, so another reduction, or another
         --  instance of the same generic unit, needs other names.

         function Unique (Name : String) return String is
           (Name (Name'First .. Name'Last - 1) & New_Label);

         procedure Rename (Name : in out Identifier.Tree) is
            Str : constant String := Strings.To_String (Name.Str);
            At_Pos : constant Natural :=
              Ada.Strings.Fixed.Index (Str, Label);
         begin
            if At_Pos > 0 then
               Name.Str := Strings.String_Lookup
                 (Str (Str'First .. At_Pos - 1) & New_Label
                  & Str (At_Pos + Label'Length .. Str'Last));
            end if;
         end Rename;

         procedure Rename_All (OT : Optional_Tree) is
         begin
            if Is_Null (OT) then
               return;
            end if;
            declare
               Item : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
            begin
               if Item in Identifier.Tree then
                  Rename (Identifier.Tree (Item));
               elsif Item in Obj_Decl.Tree then
                  Rename (Obj_Decl.Tree (Item).Name);
                  Rename_All (Obj_Decl.Tree (Item).Obj_Type);
                  Rename_All (Obj_Decl.Tree (Item).Obj_Value);
               elsif Item in Type_Decl.Tree then
                  Rename_All (Type_Decl.Tree (Item).Name);
                  Rename_All (Type_Decl.Tree (Item).Type_Definition);
               else
                  for I in 1 .. Num_Operands (Item) loop
                     Rename_All (Nth_Operand (Item, I));
                  end loop;
               end if;
            end;
         end Rename_All;

         function Partial (Name : String) return Optional_Tree is
           (Invocation.Make
              (Kind => Invocation.General_Invocation,
               Prefix => Id (Unique (Name), Where),
               Operands => Lists.Make ((1 => Id ("C@1", Where))),
               Source_Pos => Where));

         function Chunks return Optional_Tree is
            Result : constant Optional_Tree := Iterator.Make
              (Kind => Iterator.Set_Iterator,
               Name => Id ("C@1", Where),
               Is_Ref => False,
               Obj_Type => Standard_Integer (Where),
               Obj_Value => Interval
                 (Number (1, Where), Id (Unique ("N@"), Where), Where));
         begin
            Iterator.Add_Direction (Result, For_Loop_Construct.Forward_Str);
            return Result;
         end Chunks;

         function Set_Used (Value : Natural) return Optional_Tree is
           (Assign_Stmt.Make
              (Assign_Operator => Assign_Stmt.Assign_Op,
               LHS => Partial ("U@"), RHS => Number (Value, Where)));

         function If_Used (Then_Part, Else_Part : Optional_Tree)
           return Optional_Tree is
           (Conditional.Make
              (Source_Pos => Where,
               Kind => Conditional.If_Stmt,
               Cond => Binary.Make
                 (Binary.Equal_Op, Partial ("U@"), Number (1, Where),
                  Source_Pos => Where),
               Then_Part => Then_Part,
               Else_Part => Else_Part));

         procedure Declare_Alias (Name : String; Mark : Optional_Tree) is
         begin
            Lists.Append (Prologue, Type_Decl.Make
              (Name => Id (Unique (Name), Where), Is_New_Type => False,
               Type_Definition => Mark));
         end Declare_Alias;

         Iter : constant Optional_Tree := Lists.Nth_Element (T.Iterators, 1);
         Result : Optional_Tree;
      begin
         Declare_Object
           (Unique ("N@"), Standard_Integer (Where),
            (if Is_Null (T.Chunk_Spec) then Number (Default_Max_Chunks, Where)
             else Max_Chunks (T.Chunk_Spec)), Is_Var => True);
         --  A constant might be evaluated before the program starts, and
         --  Max_Chunks can raise an exception
         Declare_Alias ("Accum@", Fresh_Copy (Mark));
         Declare_Alias ("Integer@", Standard_Integer (Where));
         for I in 1 .. Lists.Length (T.Prologue) loop
            declare
               Item : constant Optional_Tree := Fresh_Copy
                 (Lists.Nth_Element (T.Prologue, I));
            begin
               Rename_All (Item);
               Lists.Append (Prologue, Item);
            end;
         end loop;
         Lists.Append
           (Prologue, Make_Loop (Chunks, Null_Optional_Tree, Set_Used (0)));

         Result := For_Loop_Construct.Make
           (Source_Pos => Where,
            Kind => For_Loop_Construct.For_Loop_Statement,
            Iterators => Lists.Make ((1 => Iter)),
            Filter => Lists.Empty_List,
            Loop_Body => If_Used
              (Combine (Fresh_Copy (T.Loop_Body), Into => Partial ("T@")),
               Instances.Sequence (Lists.Make
                 ((Assign_Stmt.Make
                     (Assign_Operator => Assign_Stmt.Assign_Op,
                      LHS => Partial ("T@"), RHS => T.Loop_Body),
                   Set_Used (1))))),
            Direction => For_Loop_Construct.Concurrent_Str,
            End_With_Values => Null_Optional_Tree,
            Check_Label => False,
            Label => Null_Optional_Tree);
         For_Loop_Construct.Tree (Tree_Ptr_Of (Result).all).Filter := T.Filter;
         For_Loop_Construct.Tree (Tree_Ptr_Of (Result).all).Chunk_Spec :=
           Chunks;
         Lists.Append (Prologue, Result);
         Lists.Append
           (Prologue, Make_Loop
              (Chunks, Null_Optional_Tree,
               If_Used (Combine (Partial ("T@")), Null_Optional_Tree)));
      end Reduce_In_Parallel;

      procedure Reduce_Value_Sequence is
         Items : constant Lists.List := Invocation.Tree
           (Tree_Ptr_Of (Parts.Prefix).all).Operands;
      begin
         if Lists.Length (Items) /= 1
           or else Is_Null (Lists.Nth_Element (Items, 1))
           or else Tree_Ptr_Of (Lists.Nth_Element (Items, 1)).all not in
             For_Loop_Construct.Tree
         then
            Fail ("A value sequence must have exactly one iterator",
                  Parts.Prefix);
            return;
         end if;
         declare
            Copy : constant Optional_Tree :=
              Fresh_Copy (Lists.Nth_Element (Items, 1));
            T : For_Loop_Construct.Tree renames
              For_Loop_Construct.Tree (Tree_Ptr_Of (Copy).all);
         begin
            if Tree_Ptr_Of (T.Loop_Body).all in Reference.Tree then
               Fail ("""use"" is not permitted in a value sequence",
                     T.Loop_Body);
               return;
            end if;
            if Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, 1)).all in
              Iterator.Tree
            then
               Declare_Prefix (Iterator.Tree (Tree_Ptr_Of
                 (Lists.Nth_Element (T.Iterators, 1)).all).Obj_Value);
            end if;
            if Strings."=" (T.Direction, For_Loop_Construct.Concurrent_Str)
              and then Reducer_Op /= null
              and then not Statically_Match
                (Param_Subtype (Reducer_Op, 1), Param_Subtype (Reducer_Op, 2))
            then
               --  RM 4.5.10 (17/6, 18/6)
               Fail ("The parameters of the reducer "
                     & Subtree_Image (Reducer) & " must have the same "
                     & "subtype in a parallel reduction", Null_Optional_Tree);
               return;
            elsif Strings."="
                (T.Direction, For_Loop_Construct.Concurrent_Str)
              and then Is_Definite
            then
               Reduce_In_Parallel (T);
            else
               Lists.Append (Prologue, Make_Loop
                 (Lists.Nth_Element (T.Iterators, 1), T.Filter,
                  Combine (T.Loop_Body)));
            end if;
         end;
      end Reduce_Value_Sequence;

      procedure Reduce_Elements is
      --  The prefix is an array or container
         Object : Optional_Tree := Fresh_Copy (Parts.Prefix);
         Iter : Optional_Tree;
      begin
         Declare_Prefix (Object);
         Iter := Iterator.Make
           (Kind => Iterator.Each_Value,
            Name => Id ("E@1", Find_Source_Pos (Object)),
            Is_Ref => True,
            Obj_Type => Null_Optional_Tree,
            Obj_Value => Object);
         Iterator.Add_Direction (Iter, For_Loop_Construct.Forward_Str);
         Lists.Append (Prologue, Make_Loop
           (Iter, Null_Optional_Tree,
            Combine (Id ("E@1", Find_Source_Pos (Object)))));
      end Reduce_Elements;

   begin  --  Expand_Reduction
      Result := Null_Optional_Tree;
      Problem := Strings.Null_U_String;
      Place := Pos;

      if Is_Null (Parts.Reducer) or else Is_Null (Parts.Initial_Value) then
         Fail ("A reduction needs a reducer and an initial value",
               Null_Optional_Tree);
         return;
      elsif Tree_Ptr_Of (Reducer).all not in Property.Tree then
         Visit_Reducers (Reducer, From, Choose_Reducer'Access);
         if Reducer_Op = null then
            --  It might be inherited, or a predefined operator
            Is_Procedure := Has_Procedure;
         end if;
      end if;

      --  RM 4.5.10 (24/5): the accumulator has the subtype of the first
      --  parameter
      Mark :=
        (if Reducer_Op /= null
         then Reference_To (Param_Subtype (Reducer_Op, 1), From, Pos)
         else Reference_To (Base_Of (Its_Type), From, Pos));
      if Is_Class_Wide then
         Mark := Qualifier.Qualify
           (Qualifiers => (Qualifier.Is_Polymorphic => True, others => False),
            Operand => Mark);
      end if;
      Declare_Object
        ("A@1", Mark, Fresh_Copy (Parts.Initial_Value), Is_Var => True);

      if Is_Value_Sequence (Parts.Prefix) then
         Reduce_Value_Sequence;
      else
         Reduce_Elements;
      end if;
      if Strings."=" (Problem, Strings.Null_U_String) then
         Result := For_Loop_Construct.Make_Declare
           (Prologue => Prologue,
            Value => Accumulator (Pos),
            Source_Pos => Pos);
      end if;
   end Expand_Reduction;

   procedure Expand_Choice
     (Choice : in out Optional_Tree; From : Region_Ptr) is
      Sym : Sym_Ptr;
      Its_Values : Static_Subtype;
      Pos : Position;
      Result, Next : Optional_Tree;

      function Literal (Value : Static_Integer) return Optional_Tree is
        (Static_Literal (Value, Sym, From, Pos));
   begin
      if Is_Null (Choice) then
         return;
      elsif Tree_Ptr_Of (Choice).all in Binary.Tree then
         if Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
           Binary.Combine_Op
         then
            Expand_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand, From);
            Expand_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand, From);
         end if;
         return;
      elsif Tree_Ptr_Of (Choice).all not in Identifier.Tree | Selection.Tree
          | Qualified_Name.Tree
      then
         return;
      end if;
      Sym := Type_Symbol (Choice, From);
      if Sym = null or else not Is_Scalar (Sym) then
         return;  --  An exception is a type, too
      end if;
      Pos := Find_Source_Pos (Choice);
      Its_Values := Static_Values (Sym);
      if not Has_Predicate (Sym) then
         --  An empty range is no problem here
         Next := Bound_Or_Base (Sym, "First", From, Pos);
         if Not_Null (Next) then
            Choice := Interval
              (Next, Bound_Or_Base (Sym, "Last", From, Pos), Pos);
         end if;
         return;
      elsif not Its_Values.Is_Known then
         Sem_Error
           (Choice, "the predicate of " & Sym_Name (Sym) &
              " is not static, so it cannot be a choice");
         return;
      elsif Its_Values.Values.Is_Empty then
         return;
      end if;
      for R of Its_Values.Values loop
         Next :=
           (if R.Low = R.High then Literal (R.Low)
            else Interval (Literal (R.Low), Literal (R.High), Pos));
         Result :=
           (if Is_Null (Result) then Next
            else Binary.Make
              (Binary.Combine_Op, Result, Next, Source_Pos => Pos));
      end loop;
      Choice := Result;
   end Expand_Choice;

   function Can_Be_Iterated (Sym : Sym_Ptr) return Boolean is
     (Sym = null
      or else
     ((for all S of Predicate_Owners (Sym) =>
         Hidden (S, "Static_Predicate") /= null)
      and then
        (not Has_Predicate (Sym) or else not Has_Variable_Bounds (Sym))));
   --  Return True if Sym can be used in a loop, RM 3.2.4 (27)

   function Without_Prefix (Value : Optional_Tree) return Optional_Tree is
   --  Return X for T'(X)
     (if Tree_Ptr_Of (Value).all in Invocation.Tree
      then Lists.Nth_Element
        (Invocation.Tree (Tree_Ptr_Of (Value).all).Operands, 1)
      else Value);

   function Value_Image
     (Position : Static_Integer; Sym : Sym_Ptr; From : Region_Ptr;
      Where : Optional_Tree) return String is
   --  Return an image of the value of the discrete type Sym with the given
   --  position, for a message
      Literals : constant Lists.List := Literals_Of (Sym);
      Result : constant String :=
        (if not Lists.Is_Empty (Literals)
         then Sym_Name (Identifier.Tree (Tree_Ptr_Of (Lists.Nth_Element
           (Literals, Natural (Position) + 1)).all))
         else Subtree_Image (Without_Prefix
           (Static_Literal
              (Position, Sym, From, Find_Source_Pos (Where)))));
   begin
      return
        (if Result (Result'First) = '#'
         then Result (Result'First + 1 .. Result'Last) else Result);
   end Value_Image;

   procedure Check_Array_Choices
     (Choices : Lists.List; Has_Others : Boolean; Index : Sym_Ptr;
      From : Region_Ptr; Problem : in out Aggregate_Problem)
   is
      Covered : Value_Set;
      All_Known : Boolean := True;

      procedure Fail (Message : String; Where : Optional_Tree) is
      begin
         if Strings."=" (Problem.Text, Strings.Null_U_String) then
            Problem := (Strings.String_Lookup (Message),
                        Find_Source_Pos (Where));
         end if;
      end Fail;

      procedure Check_Choice (Choice : Optional_Tree; Is_Only : Boolean) is
         Set : Value_Set;
         Known : Boolean;
      begin
         if Tree_Ptr_Of (Choice).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
             Binary.Combine_Op
         then
            Check_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand, False);
            Check_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand, False);
            return;
         elsif Is_Only then
            return;
         end if;
         Get_Choice_Set (Choice, Index, From, Set, Known);
         if not Known then
            All_Known := False;
            if Depends_On_Variable (Choice, From) then
               Fail ("a choice that is not static must be the only choice",
                     Choice);
            end if;
         elsif Set.Is_Empty then
            Fail ("a null range must be the only choice", Choice);
         elsif not Intersection (Set, Covered).Is_Empty then
            Fail ("there is already a value for index "
                  & Value_Image
                    (Intersection (Set, Covered).First_Element.Low, Index,
                     From, Choice), Choice);
         end if;
         Covered := Union (Covered, Set);
      end Check_Choice;
   begin
      for I in 1 .. Lists.Length (Choices) loop
         Check_Choice
           (Lists.Nth_Element (Choices, I),
            Is_Only => Lists.Length (Choices) = 1);
      end loop;
      if All_Known and then not Has_Others and then Covered.Last_Index > 1
      then
         Fail ("there is no value for index "
               & Value_Image
                 (Covered.First_Element.High + 1, Index, From,
                  Lists.Nth_Element (Choices, 1)),
               Lists.Nth_Element (Choices, 1));
      end if;
   end Check_Array_Choices;

   procedure Check_Choices
     (T : Case_Construct.Tree; From : Region_Ptr) is
   --  Check that the choices are static and different, that they cover all
   --  values of the selector, and no others, RM 5.4 (5-10).  This is not
   --  complete: nothing is reported that is not known for certain.
      Sym : Sym_Ptr;

      function Is_Name return Boolean is
        (Tree_Ptr_Of (T.Case_Selector).all in Identifier.Tree
           | Selection.Tree | Qualified_Name.Tree
         or else
           (Tree_Ptr_Of (T.Case_Selector).all in Invocation.Tree
            and then Not_Null (Invocation.Tree
              (Tree_Ptr_Of (T.Case_Selector).all).Prefix)));

      Expected, Covered, Missing : Value_Set;
      Is_Range_Known, Has_Others : Boolean := False;
      All_Known : Boolean := True;

      function Image (Position : Static_Integer) return String is
        (Value_Image (Position, Sym, From, T.Case_Selector));

      procedure Check_Choice (Choice : Optional_Tree) is
         Set : Value_Set;
         Known : Boolean;
      begin
         if Is_Null (Choice) then
            return;
         elsif Is_Box (Choice) then
            --  Expand_Case might have added it, with the selector's position
            Has_Others := Has_Others
              or else not PSC.Source_Positions."="
                (Find_Source_Pos (Choice), Find_Source_Pos (T.Case_Selector));
            return;
         elsif Tree_Ptr_Of (Choice).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
             Binary.Combine_Op
         then
            Check_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand);
            Check_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand);
            return;
         end if;
         Get_Choice_Set (Choice, Sym, From, Set, Known);
         if not Known then
            All_Known := False;
            if Depends_On_Variable (Choice, From)
              or else not Can_Be_Iterated (Type_Symbol (Choice, From))
            then
               Sem_Error (Choice, "a choice must be static");
            end if;
            return;
         end if;
         if not Intersection (Set, Covered).Is_Empty then
            Sem_Error
              (Choice, "there is already a choice for " &
                 Image (Intersection (Set, Covered).First_Element.Low));
         elsif Is_Range_Known and then not Difference (Set, Expected).Is_Empty
         then
            Sem_Error
              (Choice, "this choice is never used, since it covers values "
                 & "that " & Sym_Name (Sym) & " does not have");
         end if;
         Covered := Union (Covered, Set);
      end Check_Choice;
   begin
      if Is_Null (T.Case_Selector)
        or else Lists.Is_Empty (T.Case_Alt_List)
      then
         return;
      end if;
      Sym := Subtype_Of (T.Case_Selector, From);
      if Sym = null or else not Is_Scalar (Sym) then
         return;
      end if;
      if Is_Name and then not Has_Variable_Bounds (Sym) then
         --  Otherwise the subtype is not static, though its own bounds might
         --  be, and the values of the base range have to be covered
         Get_Subtype_Set (Sym, Expected, Is_Range_Known);
      end if;
      if not Is_Range_Known
        and then (not Is_Name or else Has_Variable_Bounds (Sym))
        and then
          (not Lists.Is_Empty (Literals_Of (Sym))
           or else Not_Null (Modulus_Of (Declared_Type (Sym)))
           or else Standard_Name (Sym) in "boolean" | "character")
      then
         Get_Subtype_Set
           (Declared_Type (Sym), Expected, Is_Range_Known,
            Ignore_Predicates => True);
      end if;
      for I in 1 .. Lists.Length (T.Case_Alt_List) loop
         Check_Choice
           (Lists.Nth_Element
              (Invocation.Tree (Tree_Ptr_Of (Reference.Tree (Tree_Ptr_Of
                 (Lists.Nth_Element (T.Case_Alt_List, I)).all).Key).all)
                   .Operands, 1));
      end loop;
      if Is_Range_Known and then All_Known and then not Has_Others then
         Missing := Difference (Expected, Covered);
         if not Missing.Is_Empty then
            Sem_Error
              ("there is no choice for " & Image (Missing.First_Element.Low),
               Find_Source_Pos (T.Case_Selector));
         end if;
      end if;
   end Check_Choices;

   procedure Expand_Case
     (T : in out Case_Construct.Tree; From : Region_Ptr) is
      Pos : Position;

      function Is_Others (Alternative : Optional_Tree) return Boolean is
        (Is_Box (Lists.Nth_Element
           (Invocation.Tree (Tree_Ptr_Of (Reference.Tree
              (Tree_Ptr_Of (Alternative).all).Key).all).Operands, 1)));
   begin
      if Is_Null (T.Case_Selector)
        or else not Has_Predicate (Subtype_Of (T.Case_Selector, From))
        or else Lists.Is_Empty (T.Case_Alt_List)
        or else Is_Others (Lists.Nth_Element
          (T.Case_Alt_List, Lists.Length (T.Case_Alt_List)))
      then
         return;
      end if;
      Pos := Find_Source_Pos (T.Case_Selector);
      Lists.Append
        (T.Case_Alt_List,
         Reference.Make
           (Key => Invocation.Make
              (Invocation.Container_Aggregate,
               Prefix => Null_Optional_Tree,
               Operands => Lists.Make ((1 => Binary.Make
                 (Binary.Closed_Interval_Op, Null_Optional_Tree,
                  Null_Optional_Tree, Source_Pos => Pos)))),
            Referent => Conditional.Make
              (Source_Pos => Pos,
               Kind =>
                 (if T.Is_Case_Expr then Conditional.If_Expr
                  else Conditional.If_Stmt),
               Cond => Require (Id ("#False", Pos), From, Pos),
               Then_Part =>
                 (if T.Is_Case_Expr then Id ("null", Pos)
                  else Control_Stmt.Make
                    (Kind => Control_Stmt.Null_Stmt,
                     Applies_To => Control_Stmt.Operation_Body,
                     Id => Null_Optional_Tree,
                     Values => Null_Optional_Tree,
                     Source_Pos => Pos)),
               Else_Part =>
                 (if T.Is_Case_Expr then Id ("null", Pos)
                  else Null_Optional_Tree))));
   end Expand_Case;

   procedure Check_Loop_Subtype
     (T : For_Loop_Construct.Tree; From : Region_Ptr) is
      Name : Optional_Tree;
      Sym : Sym_Ptr;
   begin
      for I in 1 .. Lists.Length (T.Iterators) loop
         if Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, I)).all in
           Iterator.Tree
         then
            declare
               Iter : Iterator.Tree renames Iterator.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, I)).all);
            begin
               Name := (if Not_Null (Iter.Obj_Type) then Iter.Obj_Type
                        else Iter.Obj_Value);
               Sym := (if Is_Null (Name)
                         or else Iterator."=" (Iter.Kind, Iterator.Each_Value)
                       then null else Type_Symbol (Name, From));
               if Sym /= null and then not Can_Be_Iterated (Sym) then
                  Sem_Error
                    ("a loop cannot go through " & Sym_Name (Sym) &
                       (if Has_Variable_Bounds (Sym)
                        then ", which has a predicate and is not static"
                        else ", which has a dynamic predicate"),
                     Find_Source_Pos (Name));
               end if;
            end;
         end if;
      end loop;
   end Check_Loop_Subtype;

   procedure Add_Predicate_Filter
     (T : in out For_Loop_Construct.Tree; From : Region_Ptr) is
   --  In a loop over a subtype with a static predicate, skip the values that
   --  do not satisfy it, RM 5.5 (9/4)
   begin
      if Lists.Length (T.Iterators) /= 1
        or else Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, 1)).all
          not in Iterator.Tree
      then
         return;
      end if;
      declare
         Iter : Iterator.Tree renames Iterator.Tree
           (Tree_Ptr_Of (Lists.Nth_Element (T.Iterators, 1)).all);
         Sym : Sym_Ptr;
         Test : Optional_Tree;
      begin
         if Iterator."=" (Iter.Kind, Iterator.Each_Value) then
            return;
         end if;
         Sym := Type_Symbol
           ((if Not_Null (Iter.Obj_Type) then Iter.Obj_Type
             else Iter.Obj_Value), From);
         if not Has_Predicate (Sym) then
            return;
         end if;
         if not Can_Be_Iterated (Sym) then
            return;  --  Check_Loop_Subtype complains
         end if;
         Test := Satisfies_Predicates
           (Copy_Tree (Iter.Name), Sym, From, Find_Source_Pos (Iter.Name));
         if Not_Null (T.Filter) then
            Test := Binary.Make
              (Binary.And_Then_Op, Test,
               Nth_Operand (Tree_Ptr_Of (T.Filter).all, 1),
               Source_Pos => Find_Source_Pos (Iter.Name));
         end if;
         T.Filter := Annotation.Make (Lists.Make ((1 => Test)));

         if Is_Null (Iter.Obj_Type) then
            --  Do not go through all values of Integer for "X = 0"
            declare
               Its_Values : constant Static_Subtype := Static_Values (Sym);
               Pos : constant Position := Find_Source_Pos (Iter.Obj_Value);
            begin
               if Its_Values.Is_Known and then not Its_Values.Values.Is_Empty
               then
                  Iter.Obj_Value := Interval
                    (Static_Literal
                       (Its_Values.Values.First_Element.Low, Sym, From, Pos),
                     Static_Literal
                       (Its_Values.Values.Last_Element.High, Sym, From, Pos),
                     Pos);
               end if;
            end;
         end if;
      end;
   end Add_Predicate_Filter;

end PSC.Trees.Semantics.Strict_Ada;
