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
with Ada.Containers.Vectors;
with Ada.Strings.Fixed;

with PSC.Strings;
with PSC.Trees.Annotation;
with PSC.Trees.Binary;
with PSC.Trees.Block_Stmt;
with PSC.Trees.Conditional;
with PSC.Trees.Control_Stmt;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Operation;
with PSC.Trees.Property;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Type_Decl;
with PSC.Trees.Unary;
with PSC.Trees.Semantics.Globals;
with PSC.Trees.Semantics.Info;
with PSC.Trees.Semantics.Loop_Rules;
with PSC.Trees.Semantics.Static;
with PSC.Trees.Semantics.Static_Functions;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Preelaboration is

   use PSC.Symbols;
   use PSC.Trees.Semantics.Info;
   use type PSC.Source_Positions.Source_Position;

   type Unit_Info is record
      Name  : Source_Positions.Source_Position;
      Class : Unit_Class;
      Value : Optional_Tree;
   end record;

   package Unit_Vectors is new Ada.Containers.Vectors (Positive, Unit_Info);
   Units : Unit_Vectors.Vector;

   package Position_Vectors is new Ada.Containers.Vectors
     (Positive, Source_Positions.Source_Position);
   Limited_Names : Position_Vectors.Vector;

   function Lower (Str : String) return String
     renames Ada.Characters.Handling.To_Lower;

   procedure Note_Unit
     (Name : Source_Positions.Source_Position; Class : Unit_Class;
      Value : Optional_Tree) is
   begin
      Units.Append ((Name, Class, Value));
   end Note_Unit;

   procedure Note_Limited (Name : Source_Positions.Source_Position) is
   begin
      Limited_Names.Append (Name);
   end Note_Limited;

   ------------------------ Library units ------------------------

   function Class_At (Name : Source_Positions.Source_Position)
     return Unit_Class is
   --  Return the class of the unit whose name is declared at Name
      Result : Unit_Class := Normal;
      Is_True, Known : Boolean;
   begin
      for Unit of Units loop
         if Unit.Name = Name then
            if Is_Null (Unit.Value) then
               Is_True := True;
            else
               Is_True := Loop_Rules.Static_Boolean
                 (Unit.Value, Library_Region, Known);
               Is_True := Is_True or else not Known;
            end if;
            if Is_True then
               Result := Unit_Class'Max (Result, Unit.Class);
            end if;
         end if;
      end loop;
      return Result;
   end Class_At;

   function Name_Position (Decl : Optional_Tree)
     return Source_Positions.Source_Position is
     (if Is_Null (Decl) then Source_Positions.Null_Source_Position
      elsif Tree_Ptr_Of (Decl).all in Module.Tree
      then Find_Source_Pos (Module.Tree (Tree_Ptr_Of (Decl).all).Name)
      elsif Tree_Ptr_Of (Decl).all in Operation.Tree
      then Find_Source_Pos (Operation.Tree (Tree_Ptr_Of (Decl).all).Name)
      else Source_Positions.Null_Source_Position);

   function Class_Of (Unit : Sym_Ptr) return Unit_Class is
      Next : Sym_Ptr := Unit;
      Result : Unit_Class := Normal;
   begin
      if Unit = null or else Unit.Enclosing_Region = null then
         return Normal;
      end if;
      Next := Lookup_In_Region (Unit.Enclosing_Region, Unit.Str);
      while Next /= null loop
         Result := Unit_Class'Max
           (Result, Class_At (Name_Position (Next.Definition)));
         if Next.Sem_Info /= null
           and then Next.Sem_Info.all in Module_Semantic_Info'Class
           and then Module_Sem_Ptr (Next.Sem_Info).Other_Part /= null
         then
            Result := Unit_Class'Max
              (Result, Class_At (Name_Position
                 (Module_Sem_Ptr (Next.Sem_Info).Other_Part.Definition)));
         end if;
         Next := Next_Homonym_In_Region (Next);
      end loop;
      return Result;
   end Class_Of;

   function Parent_Name (Name : Optional_Tree) return Optional_Tree is
   --  If Name is that of a child unit, then return the one of its parent
     (if Is_Null (Name) then Null_Optional_Tree
      elsif Tree_Ptr_Of (Name).all in Qualified_Name.Tree
      then Qualified_Name.Tree (Tree_Ptr_Of (Name).all).Prefix
      elsif Tree_Ptr_Of (Name).all in Selection.Tree
      then Selection.Tree (Tree_Ptr_Of (Name).all).Prefix
      else Null_Optional_Tree);

   function Adjective (Class : Unit_Class) return String is
     (if Class = Pure then "pure" else "preelaborated");

   procedure Check_Value (Info : Unit_Info) is
   --  Check the definition of an aspect, RM 13.1.1 (32/4)
      Known, Is_True : Boolean;
      Its_Type : Sym_Ptr;
   begin
      Is_True := Loop_Rules.Static_Boolean (Info.Value, Library_Region, Known);
      pragma Unreferenced (Is_True);
      if Known and then Tree_Ptr_Of (Info.Value).all in
        Identifier.Tree | Selection.Tree
      then
         Its_Type := Strict_Ada.Declared_Type
           (Strict_Ada.Subtype_Of (Info.Value, Library_Region));
         Known := Its_Type = null
           or else Lower (Sym_Name (Its_Type)) = "boolean";
      end if;
      if not Known then
         Sem_Error
           (Info.Value, "the value of the aspect "
            & (if Info.Class = Pure then "Pure" else "Preelaborate")
            & " must be a static expression of type Boolean that does not "
            & "mention what is declared in the unit (RM 13.1.1)");
      end if;
   end Check_Value;

   procedure Check_Unit (Name : Optional_Tree; Imports : Lists.List) is
      Unit  : Sym_Ptr;
      Class : Unit_Class;

      procedure Check_Dependence (Other_Name : Optional_Tree;
                                  Is_Parent : Boolean)
      is
         Other : constant Sym_Ptr :=
           Lookup_Standalone_Item (Library_Region, Other_Name);
         Its_Class : Unit_Class;
         Pos : constant Source_Positions.Source_Position :=
           Find_Source_Pos (Other_Name);
      begin
         if Other = null
           or else (for some P of Limited_Names => P = Pos)
         then
            return;
         end if;
         Its_Class := Class_Of (Other);
         if Its_Class < Class then
            Sem_Error
              ("A " & Adjective (Class) & " library unit cannot "
               & (if Is_Parent then "be a child of " else "depend on ")
               & Subtree_Image (Other_Name) & ", which is not "
               & (if Class = Pure then "pure" else "pure or preelaborated")
               & " (RM 10.2.1)", Pos);
         end if;
      end Check_Dependence;
   begin
      if Units.Is_Empty or else Is_Null (Name)
        or else Globals.Is_In_Library (Find_Source_Pos (Name))
      then
         return;
      end if;
      for Info of Units loop
         if Info.Name = Find_Source_Pos (Name) and then Not_Null (Info.Value)
         then
            Check_Value (Info);
         end if;
      end loop;
      Unit := Lookup_Standalone_Item (Library_Region, Name);
      if Unit = null then
         return;
      end if;
      Class := Class_Of (Unit);
      if Class = Normal then
         return;
      end if;
      if Not_Null (Parent_Name (Name)) then
         Check_Dependence (Parent_Name (Name), Is_Parent => True);
      end if;
      for I in 1 .. Lists.Length (Imports) loop
         declare
            Import : constant Optional_Tree := Lists.Nth_Element (Imports, I);
            Strs : constant Str_Array := Name_Strings (Import);
         begin
            if Strings.To_String (Strs (Strs'Last)) /= "*" then
               Check_Dependence (Import, Is_Parent => False);
            end if;
         end;
      end loop;
   end Check_Unit;

   -------------------- Preelaborable initialization --------------------

   function Problem
     (Expr : Optional_Tree; From : Region_Ptr; Class : Unit_Class)
      return String;
   --  If the evaluation of Expr performs an action that is not allowed when
   --  a unit of the given class is elaborated, then return what it does, else
   --  an empty string

   function Unit_Name (Name : String) return String is
   --  The type of a single task or protected object T is T@Unit
     (if Name'Length > 5
        and then Name (Name'Last - 4 .. Name'Last) = "@Unit"
      then Name (Name'First .. Name'Last - 5) else Name);

   function Category_Of (Sym : Sym_Ptr) return Module.Category_Enum is
      Def : constant Optional_Tree := Strict_Ada.Module_Of (Sym);
   begin
      return
        (if Is_Null (Def) or else Tree_Ptr_Of (Def).all not in Module.Tree
         then Module.Other_Type
         else Module.Tree (Tree_Ptr_Of (Def).all).Category);
   end Category_Of;

   function Has_Entries (Sym : Sym_Ptr) return Boolean is
   --  Return True if the protected type Sym has an entry
      Prefix : constant String := Unit_Name (Sym_Name (Sym)) & "@Barrier@";
   begin
      return
        (for some I in 1 .. Num_Symbols_In_Region (Sym.Enclosing_Region) =>
           Ada.Strings.Fixed.Index
             (Sym_Name (Nth_Symbol_In_Region (Sym.Enclosing_Region, I)),
              Prefix) = 1);
   end Has_Entries;

   function Is_Formal (Sym : Sym_Ptr) return Boolean is
   --  Return True for a formal type, or its actual type in an instance
     (Not_Null (Sym.Definition)
      and then Tree_Ptr_Of (Sym.Definition).all in Type_Decl.Tree
      and then
        (Not_Null
           (Type_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Formal)
         or else Type_Decl."/="
           (Type_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Info.Class,
            Type_Decl.Not_Formal)));

   package Sym_Vectors is new Ada.Containers.Vectors (Positive, Sym_Ptr);
   Presumed : Sym_Vectors.Vector;
   --  Formal types that are presumed to have preelaborable initialization

   function Aspect_Is_True (Sym : Sym_Ptr) return Boolean is
   --  Return True if the aspect is specified as True for the type
      Func : constant Sym_Ptr := Strict_Ada.Hidden (Sym, "Preelab");
      Value, Known : Boolean;
   begin
      if Func = null or else Is_Null (Func.Definition)
        or else Tree_Ptr_Of (Func.Definition).all not in Operation.Tree
      then
         return False;
      end if;
      Value := Loop_Rules.Static_Boolean
        (Reference.Tree (Tree_Ptr_Of (Lists.Nth_Element
           (Operation.Tree (Tree_Ptr_Of (Func.Definition).all).Aspects,
            1)).all).Referent, Func.Enclosing_Region, Known);
      return Value or else not Known;
   end Aspect_Is_True;

   function Overrides_Initialize (Sym : Sym_Ptr) return Boolean is
   --  Return True if there is a procedure Initialize for the type Sym itself
   --  that is not null
      Op : Sym_Ptr;
   begin
      if Sym.Sem_Info = null
        or else Sym.Sem_Info.all not in Type_Semantic_Info'Class
        or else not Static.Is_Controlled (Type_Sem_Ptr (Sym.Sem_Info))
        or else Globals.Is_In_Library (Sym.Source_Pos)
      then
         return False;
      end if;
      Op := Lookup_In_Region
        (Sym.Enclosing_Region, Strings.String_Lookup ("Initialize"));
      while Op /= null loop
         if Op.Kind = Operation_Sym_Kind and then Not_Null (Op.Definition)
           and then Tree_Ptr_Of (Op.Definition).all in Operation.Tree
         then
            declare
               Def : Operation.Tree renames
                 Operation.Tree (Tree_Ptr_Of (Op.Definition).all);
            begin
               if Lists.Length (Def.Operation_Inputs) = 1
                 and then Strict_Ada.Type_Symbol
                   (Strict_Ada.Param_Type
                      (Lists.Nth_Element (Def.Operation_Inputs, 1)),
                    Op.Enclosing_Region) = Sym
                 and then not
                   (Def.Is_Def and then Not_Null (Def.Statements)
                    and then Tree_Ptr_Of (Def.Statements).all in
                      Control_Stmt.Tree)
               then
                  return True;
               end if;
            end;
         end if;
         Op := Next_Homonym_In_Region (Op);
      end loop;
      return False;
   end Overrides_Initialize;

   function Has_Class_Invariant (Sym : Sym_Ptr; Depth : Natural := 0)
     return Boolean is
   --  Return True if Type_Invariant'Class applies to the type Sym
     (Sym /= null and then Depth < 30
      and then
        (Strict_Ada.Hidden (Sym, "Class_Invariant") /= null
         or else Has_Class_Invariant
           (Strict_Ada.Record_Parent (Sym), Depth + 1)
         or else
           (for some I in 1 .. Strict_Ada.Num_Progenitors (Sym) =>
              Has_Class_Invariant
                (Strict_Ada.Progenitor (Sym, I), Depth + 1))));

   Max_Depth : constant := 30;

   function Has_Preelab
     (Mark : Sym_Ptr; From : Region_Ptr; Ignore_Aspect : Boolean;
      Depth : Natural) return Boolean
   is
      Sym : constant Sym_Ptr :=
        (if Mark = null then null else Strict_Ada.Declared_Type (Mark));
      Parent, Init : Sym_Ptr;

      function Is_Default_Of (Value : Optional_Tree) return Boolean is
        (Tree_Ptr_Of (Value).all in Property.Tree
         and then Subtree_Image (Property.Tree
           (Tree_Ptr_Of (Value).all).Property_Id) = "@Default");

      function Is_OK (Value : Optional_Tree) return Boolean is
      --  Value is the initial value of a component in T@Init
         Its_Type : Optional_Tree;
      begin
         if Is_Null (Value) then
            return True;
         elsif Tree_Ptr_Of (Value).all in Conditional.Tree then
            --  A component of a variant
            return Is_OK
              (Conditional.Tree (Tree_Ptr_Of (Value).all).Then_Part);
         elsif Is_Default_Of (Value) then
            Its_Type := Property.Tree (Tree_Ptr_Of (Value).all).Operand;
            if Tree_Ptr_Of (Its_Type).all in Invocation.Tree then
               if Problem (Its_Type, Init.Enclosing_Region, Preelaborated)
                 /= ""
               then
                  return False;
               end if;
               Its_Type :=
                 Invocation.Tree (Tree_Ptr_Of (Its_Type).all).Prefix;
            end if;
            return Has_Preelab
              (Strict_Ada.Type_Symbol (Its_Type, Init.Enclosing_Region),
               From, False, Depth + 1);
         end if;
         return Problem
           (Value, (if Init.Nested_Region /= null then Init.Nested_Region
                    else Init.Enclosing_Region), Preelaborated) = "";
      end Is_OK;

      function Components_Are_OK return Boolean is
      --  Check the components of a record or protected type
         Def : constant Optional_Tree := Strict_Ada.Module_Of (Sym);
      begin
         if Not_Null (Def) and then Tree_Ptr_Of (Def).Sem_Info /= null
           and then Tree_Ptr_Of (Def).Sem_Info.all in
             Module_Semantic_Info'Class
         then
            --  RM 10.2.1 (11.3/6)
            declare
               Region : constant Region_Ptr :=
                 Module_Sem_Ptr (Tree_Ptr_Of (Def).Sem_Info).Nested_Region;
               Comp : Sym_Ptr;
            begin
               for I in 1 .. (if Region = null then 0
                              else Num_Symbols_In_Region (Region))
               loop
                  Comp := Nth_Symbol_In_Region (Region, I);
                  if Comp.Kind = Object_Sym_Kind
                    and then Not_Null (Comp.Definition)
                    and then Tree_Ptr_Of (Comp.Definition).all in Obj_Decl.Tree
                    and then Strict_Ada.Has_Dynamic_Predicate
                      (Strict_Ada.Type_Symbol
                         (Obj_Decl.Tree
                            (Tree_Ptr_Of (Comp.Definition).all).Obj_Type,
                          Region))
                  then
                     return False;
                  end if;
               end loop;
            end;
         end if;
         Init := Strict_Ada.Hidden (Sym, "Init");
         if Init = null or else Is_Null (Init.Definition)
           or else Tree_Ptr_Of (Init.Definition).all not in Operation.Tree
         then
            return True;
         end if;
         declare
            Agg : constant Optional_Tree :=
              Operation.Tree (Tree_Ptr_Of (Init.Definition).all).Statements;
         begin
            if Is_Null (Agg) or else Tree_Ptr_Of (Agg).all not in Invocation.Tree
            then
               return True;
            end if;
            for I in 1 .. Lists.Length
              (Invocation.Tree (Tree_Ptr_Of (Agg).all).Operands)
            loop
               declare
                  Item : constant Optional_Tree := Lists.Nth_Element
                    (Invocation.Tree (Tree_Ptr_Of (Agg).all).Operands, I);
               begin
                  if Tree_Ptr_Of (Item).all in Reference.Tree
                    and then Ada.Strings.Fixed.Index (Subtree_Image
                      (Reference.Tree (Tree_Ptr_Of (Item).all).Key), "@") = 0
                    and then not Is_OK
                      (Reference.Tree (Tree_Ptr_Of (Item).all).Referent)
                  then
                     return False;
                  end if;
               end;
            end loop;
         end;
         return True;
      end Components_Are_OK;
   begin
      if Sym = null or else Sym.Enclosing_Region = null
        or else Depth > Max_Depth
      then
         return True;
      end if;

      if Not_Null (Sym.Definition)
        and then Tree_Ptr_Of (Sym.Definition).all in Type_Decl.Tree
        and then Type_Decl."/="
          (Type_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Info.Class,
           Type_Decl.Not_Formal)
        and then Strict_Ada.Is_Record (Sym)
      then
         --  A formal private or derived type
         return Aspect_Is_True (Sym) or else Presumed.Contains (Sym);
      elsif Sym.Sem_Info /= null
        and then Sym.Sem_Info.all in Type_Semantic_Info'Class
        and then not Ignore_Aspect
        and then Static.Is_Private_In (Type_Sem_Ptr (Sym.Sem_Info), From)
      then
         if Globals.Is_In_Library (Sym.Source_Pos) then
            --  Most private types of preelaborated units have the aspect in
            --  the RM; the library itself leaves it out
            return Ada.Strings.Fixed.Index
                (Lower (Sym_Full_Name (Sym)), "stream_io.") /= 0
              or else Lower (Sym_Name (Sym)) not in
              "suspension_object" | "root_buffer_type" | "buffer_type"
                | "big_integer" | "big_real" | "storage_stream_type"
                | "stream_type" | "time" | "time_span" | "generator" | "state"
                | "file_type" | "directory_entry_type" | "search_type";
         end if;
         return Aspect_Is_True (Sym);
      end if;

      case Category_Of (Sym) is
         when Module.Interface_Category =>
            return not Has_Class_Invariant (Sym);
         when Module.Task_Type =>
            return False;
         when Module.Protected_Type =>
            --  For a single protected object, the aspect is not required
            return not Has_Entries (Sym)
              and then
                (Ignore_Aspect or else Aspect_Is_True (Sym)
                 or else Unit_Name (Sym_Name (Sym)) /= Sym_Name (Sym))
              and then Components_Are_OK;
         when others => null;
      end case;

      if Strict_Ada.Is_Scalar (Sym)
        or else Strict_Ada.Designated_Type (Sym) /= null
        or else Strict_Ada.Is_Access_To_Subprogram (Sym)
      then
         return True;
      elsif Strict_Ada.Is_Array (Sym) then
         return Has_Preelab
           (Strict_Ada.Find (Strict_Ada.Row_Type (Sym, 20), "Comp"), From,
            False, Depth + 1);
      elsif Overrides_Initialize (Sym) then
         return False;
      end if;
      Parent := Strict_Ada.Record_Parent (Sym);
      if Parent = null then
         Parent := Strict_Ada.Parent (Sym);
      end if;
      if Parent /= null and then Parent /= Sym
        and then not Has_Preelab (Parent, From, False, Depth + 1)
      then
         return False;
      end if;
      return Components_Are_OK;
   end Has_Preelab;

   function Has_Preelaborable_Initialization
     (Sym : Sym_Ptr; From : Region_Ptr) return Boolean is
     (Has_Preelab (Sym, From, Ignore_Aspect => False, Depth => 0));

   function Is_Elementary (Sym : Sym_Ptr) return Boolean is
   --  Return True for an elementary type that is not declared as private
      Its_Type : constant Sym_Ptr := Strict_Ada.Declared_Type (Sym);

      function Is_Private (S : Sym_Ptr) return Boolean is
        (Not_Null (S.Definition)
         and then Tree_Ptr_Of (S.Definition).all in Type_Decl.Tree
         and then Not_Null (Type_Decl.Tree
           (Tree_Ptr_Of (S.Definition).all).Partial_View));
   begin
      return
        (Strict_Ada.Is_Scalar (Its_Type)
         or else Strict_Ada.Designated_Type (Its_Type) /= null
         or else Strict_Ada.Is_Access_To_Subprogram (Its_Type))
        and then not Is_Private (Its_Type) and then not Is_Private (Sym)
        and then not Is_Formal (Sym);
   end Is_Elementary;

   function Is_Package (Region : Region_Ptr) return Boolean is
     (Region /= null
      and then (Region.Kind = Module_Region_Kind
                or else Globals.Is_Local_Package_Region (Region)));

   procedure Check_Attribute (T : Property.Tree; From : Region_Ptr) is
      Sym : constant Sym_Ptr := Strict_Ada.Type_Symbol (T.Operand, From);
   begin
      if Sym = null or else Is_Formal (Sym)
        or else Globals.Is_In_Library (T.Source_Pos)
      then
         return;
      elsif Is_Elementary (Sym) or else not Is_Package (Sym.Enclosing_Region)
      then
         Sem_Error
           (T.Operand, "the prefix of Preelaborable_Initialization must be a "
            & "composite type declared in the visible part of a package, or "
            & "a formal private or derived type (RM 10.2.1(11.9/6))");
      end if;
   end Check_Attribute;

   procedure Check_Aspect (Func : Operation.Tree; From : Region_Ptr) is
      Suffix : constant String := "@Preelab";
   begin
      if Ada.Strings.Fixed.Tail (Subtree_Image (Func.Name), Suffix'Length) =
          Suffix
        and then not Is_Package (From)
      then
         Sem_Error
           (Lists.Nth_Element (Func.Aspects, 1),
            "Preelaborable_Initialization can only be specified for a type "
            & "in the visible part of a package, or a formal type "
            & "(RM 10.2.1(11.9/6))");
      end if;
   end Check_Aspect;

   procedure Check_Actual
     (Mark, Value : Optional_Tree; Sym : Sym_Ptr; What : String;
      From, Place : Region_Ptr)
   is
      Is_True, Known : Boolean;
   begin
      if Is_Null (Value) then
         return;
      end if;
      Is_True := Loop_Rules.Static_Boolean (Value, From, Known);
      if Known and then Is_True and then not Has_Preelab (Sym, Place, False, 0)
      then
         Sem_Error
           (Mark, What & " must have preelaborable initialization "
            & "(RM 10.2.1(11.20/6))");
      end if;
   end Check_Actual;

   procedure Presume_Prefixes (OT : Optional_Tree; From : Region_Ptr) is
   --  Add the formal types that are prefixes of attributes in OT to Presumed
      Sym : Sym_Ptr;
   begin
      if Is_Null (OT) then
         return;
      elsif Tree_Ptr_Of (OT).all in Property.Tree then
         Sym := Strict_Ada.Type_Symbol
           (Property.Tree (Tree_Ptr_Of (OT).all).Operand, From);
         if Sym /= null and then Is_Formal (Sym)
           and then Is_Null
             (Type_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Formal)
         then
            --  Not an actual type
            Presumed.Append (Sym);
         end if;
         return;
      end if;
      for I in 1 .. Num_Operands (Tree_Ptr_Of (OT).all) loop
         Presume_Prefixes (Nth_Operand (Tree_Ptr_Of (OT).all, I), From);
      end loop;
   end Presume_Prefixes;

   procedure Check_Type_Aspects (From : Region_Ptr) is
      Suffix : constant String := "@Preelab";
   begin
      for I in 1 .. Num_Symbols_In_Region (From) loop
         declare
            Func : constant Sym_Ptr := Nth_Symbol_In_Region (From, I);
            Name : constant String := Sym_Name (Func);
            Sym  : Sym_Ptr;
            Aspect : Optional_Tree;
         begin
            if Name'Length > Suffix'Length
              and then Name (Name'Last - Suffix'Length + 1 .. Name'Last) =
                Suffix
              and then Not_Null (Func.Definition)
              and then Tree_Ptr_Of (Func.Definition).all in Operation.Tree
            then
               Sym := Lookup_In_Region
                 (From, Strings.String_Lookup
                    (Name (Name'First .. Name'Last - Suffix'Length)));
               Aspect := Lists.Nth_Element
                 (Operation.Tree
                    (Tree_Ptr_Of (Func.Definition).all).Aspects, 1);
               if Sym /= null and then not Is_Formal (Sym) then
                  --  RM 10.2.1 (11.20/6): presume that the formal types whose
                  --  attribute is mentioned have it
                  Presume_Prefixes (Aspect, Func.Enclosing_Region);
               end if;
               if Sym /= null and then Is_Formal (Sym)
                 and then Type_Decl.Tree
                   (Tree_Ptr_Of (Sym.Definition).all).Info.Class not in
                     Type_Decl.Not_Formal | Type_Decl.Formal_Private
                       | Type_Decl.Formal_Derived
               then
                  Sem_Error
                    (Aspect, "the aspect Preelaborable_Initialization can "
                     & "only be specified for a formal type that is private or "
                     & "derived (RM 10.2.1(11.9/6))");
               elsif Sym = null or else Is_Formal (Sym)
                 or else (Presumed.Is_Empty and then not Aspect_Is_True (Sym))
               then
                  null;
               elsif Is_Elementary (Sym) then
                  Sem_Error
                    ("The aspect Preelaborable_Initialization can only be "
                     & "specified for a composite or private type "
                     & "(RM 10.2.1(11.9/6))",
                     Find_Source_Pos (Aspect));
               elsif Has_Class_Invariant (Sym)
                 or else Strict_Ada.Has_Dynamic_Predicate (Sym)
               then
                  Sem_Error
                    (Sym_Name (Sym) & " cannot have preelaborable "
                     & "initialization, since an aspect "
                     & (if Has_Class_Invariant (Sym)
                        then "Type_Invariant'Class" else "Dynamic_Predicate")
                     & " applies to it (RM 10.2.1(11.18/6))",
                     Find_Source_Pos (Aspect));
               elsif not Has_Preelab
                   (Sym, From, Ignore_Aspect => True, Depth => 0)
               then
                  Sem_Error
                    (Sym_Name (Sym) & " does not have preelaborable "
                     & "initialization (RM 10.2.1(11.20/6))",
                     Find_Source_Pos (Aspect));
               end if;
               Presumed.Clear;
            end if;
         end;
      end loop;
   end Check_Type_Aspects;

   ------------------------ Elaboration ------------------------

   function Problem
     (Expr : Optional_Tree; From : Region_Ptr; Class : Unit_Class)
      return String is

      function Is_Literal (Op : Operation.Tree) return Boolean is
      --  Return True for an enumeration literal
        (Op.Is_Expression_Function
         and then Lists.Is_Empty (Op.Operation_Inputs)
         and then Not_Null (Op.Statements)
         and then Ada.Strings.Fixed.Head
           (Subtree_Image (Invocation.Remove_Parentheses (Op.Statements)),
            1) = "#");

      function Is_Conversion (Sym : Sym_Ptr) return Boolean is
      --  Return True for the functions in RM 10.2.1 (7.2/5 .. 7.4/5)
         Region : Region_Ptr := Sym.Enclosing_Region;
      begin
         if Not_Null (Sym.Definition)
           and then Tree_Ptr_Of (Sym.Definition).all in Operation.Tree
           and then Lower (Subtree_Image (Operation.Tree
             (Tree_Ptr_Of (Sym.Definition).all).Name)) = "unchecked_conversion"
         then
            --  An instance of Ada.Unchecked_Conversion
            return True;
         end if;
         while Region /= null loop
            if Region.Associated_Symbol /= null
              and then Not_Null (Region.Associated_Symbol.Definition)
              and then Tree_Ptr_Of (Region.Associated_Symbol.Definition).all
                in Module.Tree
            then
               declare
                  Unit : Module.Tree renames Module.Tree (Tree_Ptr_Of
                    (Region.Associated_Symbol.Definition).all);
                  Name : constant String := Lower
                    (Subtree_Image (Unit.Name)
                     & (if Is_Null (Unit.Instance_Of) then ""
                        else " " & Subtree_Image (Unit.Instance_Of)));
               begin
                  if Ada.Strings.Fixed.Index
                       (Name, "unchecked_conversion") /= 0
                    or else Ada.Strings.Fixed.Index
                       (Name, "storage_elements") /= 0
                    or else Ada.Strings.Fixed.Index
                       (Name, "address_to_access_conversions") /= 0
                  then
                     return True;
                  end if;
               end;
            end if;
            Region := Region.Enclosing_Region;
         end loop;
         return False;
      end Is_Conversion;

      function Is_Predefined (Sym : Sym_Ptr; Depth : Natural := 0)
        return Boolean
      is
      --  Return True if the function Sym renames a predefined operator, or
      --  is the formal function of an instance that has one as the actual
         Equiv : Optional_Tree;
         Other : Sym_Ptr;
      begin
         if Is_Null (Sym.Definition)
           or else Tree_Ptr_Of (Sym.Definition).all not in Operation.Tree
         then
            return True;
         end if;
         Equiv := Operation.Tree (Tree_Ptr_Of (Sym.Definition).all).Op_Equiv;
         if Is_Null (Equiv) or else Depth > 10 then
            return False;
         end if;
         if Ada.Strings.Fixed.Index
             (Lower (Subtree_Image (Equiv)), "standard.""") = 1
         then
            return True;
         end if;
         Other := Strict_Ada.Name_Symbol (Equiv, Sym.Enclosing_Region);
         return
           (if Other = null
            then Ada.Strings.Fixed.Index (Subtree_Image (Equiv), """") /= 0
            else Other.Kind = Operation_Sym_Kind
              and then
                (not Is_Strict_Ada_Region (Other.Enclosing_Region)
                 or else Is_Predefined (Other, Depth + 1)));
      end Is_Predefined;

      function Is_Allowed_Call
        (Name : Optional_Tree; First : Sym_Ptr; Num_Actuals : Natural)
         return Boolean
      is
         Next : Sym_Ptr := First;
      begin
         if Static_Functions.Find (Name, From, Num_Actuals) /= null then
            return True;
         end if;
         while Next /= null loop
            if Next.Kind /= Operation_Sym_Kind
              or else Next.Enclosing_Region = null
              or else not Is_Strict_Ada_Region (Next.Enclosing_Region)
              or else Is_Null (Next.Definition)
              or else Tree_Ptr_Of (Next.Definition).all not in Operation.Tree
              or else Is_Literal
                (Operation.Tree (Tree_Ptr_Of (Next.Definition).all))
              or else Is_Conversion (Next)
              or else Is_Predefined (Next)
            then
               return True;
            end if;
            Next := Next_Homonym_In_Region (Next);
         end loop;
         return False;
      end Is_Allowed_Call;

      function Is_Formal_Object (Sym : Sym_Ptr) return Boolean is
      --  Return True for a formal object as seen in a generic unit
         Unit : constant Sym_Ptr := Sym.Enclosing_Region.Associated_Symbol;
      begin
         if Unit = null or else Is_Null (Unit.Definition)
           or else Tree_Ptr_Of (Unit.Definition).all not in Module.Tree
           or else not Module.Tree
             (Tree_Ptr_Of (Unit.Definition).all).Is_Sample
         then
            return False;
         end if;
         return Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
           and then Not_Null (Obj_Decl.Tree
             (Tree_Ptr_Of (Sym.Definition).all).Obj_Value)
           and then Ada.Strings.Fixed.Index
             (Subtree_Image (Obj_Decl.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Obj_Value),
              "Sample_Values") /= 0;
      end Is_Formal_Object;

      function Applies (Op : Sym_Ptr; T : Trees.Tree'Class) return Boolean is
      --  Return True if the first operand of T and its result have the types
      --  of the operator Op.  If T calls a predefined operator, then Op can
      --  be another one that is visible.
         Func : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Op.Definition).all);

         function Same (Mark : Optional_Tree; Value : Optional_Tree)
           return Boolean
         is
            Formal : constant Sym_Ptr :=
              Strict_Ada.Type_Symbol (Mark, Op.Enclosing_Region);
            Actual : constant Sym_Ptr := Strict_Ada.Subtype_Of (Value, From);
         begin
            if Formal /= null and then Actual = null
              and then Not_Null (Value)
              and then Tree_Ptr_Of (Value).all in Identifier.Tree
              and then not Strict_Ada.Is_Scalar (Formal)
            then
               return False;  --  The value is a numeric literal
            end if;
            return Formal = null or else Actual = null
              or else Strict_Ada.Declared_Type (Formal) =
                Strict_Ada.Declared_Type (Actual);
         end Same;
      begin
         return Lists.Is_Empty (Func.Operation_Inputs)
           or else
             (Same (Strict_Ada.Param_Type
                      (Lists.Nth_Element (Func.Operation_Inputs, 1)),
                    (if T in Binary.Tree then Binary.Tree (T).Left_Operand
                     else Unary.Tree (T).Operand))
              and then
                (T in Unary.Tree
                 or else Same
                   (Strict_Ada.Param_Type
                      (Lists.Nth_Element
                         (Func.Operation_Inputs,
                          Lists.Length (Func.Operation_Inputs))),
                    Binary.Tree (T).Right_Operand)));
      end Applies;

      function Called_Operator (T : Trees.Tree'Class) return String is
      --  Return the name of the operator called by T, which has been
      --  resolved, if this is not a predefined one
         Sem  : Sem_Ptr;
         Op   : Sym_Ptr;
         Name : Optional_Tree;
      begin
         if T.Sem_Info = null then
            return "";
         end if;
         Sem := Sem_Ptr (Underlying_Sem_Info (Optional (T)));
         if Sem = null or else Sem.all not in Call_Semantic_Info'Class
           or else Is_Null (Call_Sem_Ptr (Sem).Equiv_Invocation)
           or else Tree_Ptr_Of (Call_Sem_Ptr (Sem).Equiv_Invocation).all
             not in Invocation.Tree
         then
            return "";
         end if;
         Name := Invocation.Tree (Tree_Ptr_Of
           (Call_Sem_Ptr (Sem).Equiv_Invocation).all).Prefix;
         if Is_Null (Name) or else Sem_Info (Name) = null then
            return "";
         end if;
         Sem := Sem_Ptr (Underlying_Sem_Info (Resolved_Tree (Name)));
         if Sem = null then
            return "";
         elsif Sem.all in Resolved_Operation_Info'Class
           and then Resolved_Op_Ptr (Sem).Op_Sem /= null
         then
            Op := Resolved_Op_Ptr (Sem).Op_Sem.Associated_Symbol;
         else
            Op := Sem.Associated_Symbol;
         end if;
         if Op = null or else Op.Enclosing_Region = null
           or else not Is_Strict_Ada_Region (Op.Enclosing_Region)
           or else Globals.Is_In_Library (Op.Source_Pos)
           or else Ada.Strings.Fixed.Index (Sym_Name (Op), """") /= 1
           or else Is_Predefined (Op) or else not Applies (Op, T)
         then
            return "";
         end if;
         return Sym_Name (Op);
      end Called_Operator;

      function Is_Private_Here (Sym : Sym_Ptr) return Boolean is
         Its_Type : constant Sym_Ptr :=
           (if Sym = null then null else Strict_Ada.Declared_Type (Sym));
      begin
         return Its_Type /= null and then Its_Type.Sem_Info /= null
           and then Its_Type.Sem_Info.all in Type_Semantic_Info'Class
           and then Static.Is_Private_In
             (Type_Sem_Ptr (Its_Type.Sem_Info), From);
      end Is_Private_Here;

      function Is_Static_Object (Name : Optional_Tree; Sym : Sym_Ptr)
        return Boolean is
      begin
         if Is_Private_Here (Strict_Ada.Subtype_Of (Name, From)) then
            return False;
         elsif Is_Formal_Object (Sym) then
            return False;  --  RM 10.2.1 (10.3/2)
         elsif Globals.Is_In_Library (Sym.Source_Pos)
           or else Tree_Ptr_Of (Sym.Definition).all not in Obj_Decl.Tree
         then
            return True;
         end if;
         declare
            Decl : Obj_Decl.Tree renames
              Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all);
            Its_Type : constant Sym_Ptr :=
              Strict_Ada.Subtype_Of (Name, From);
         begin
            return
              (Is_Null (Decl.Obj_Type) and then not Decl.Is_Renamed_Value)
              --  A named number, or a hidden constant
              or else
              (not Strict_Ada.Depends_On_Variable (Name, From)
               and then
                 (Strict_Ada.Is_Scalar (Its_Type)
                  or else
                    (Not_Null (Decl.Obj_Value)
                     and then Tree_Ptr_Of (Decl.Obj_Value).all
                       in Identifier.Tree
                     and then Ada.Strings.Fixed.Head
                       (Subtree_Image (Decl.Obj_Value), 1) = """")));
         end;
      end Is_Static_Object;

      function Check_Operands (T : Trees.Tree'Class) return String is
      begin
         for I in 1 .. Num_Operands (T) loop
            declare
               Result : constant String :=
                 Problem (Nth_Operand (T, I), From, Class);
            begin
               if Result /= "" then
                  return Result;
               end if;
            end;
         end loop;
         return "";
      end Check_Operands;

      function Check_Actuals (Operands : Lists.List) return String is
      begin
         for I in 1 .. Lists.Length (Operands) loop
            declare
               Result : constant String :=
                 Problem (Lists.Nth_Element (Operands, I), From, Class);
            begin
               if Result /= "" then
                  return Result;
               end if;
            end;
         end loop;
         return "";
      end Check_Actuals;

      Sym : Sym_Ptr;
   begin
      if Is_Null (Expr) then
         return "";
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Expr).all;
      begin
         if T in Identifier.Tree | Selection.Tree | Qualified_Name.Tree then
            if Ada.Strings.Fixed.Index (Subtree_Image (Expr), "@") /= 0 then
               return "";
            end if;
            Sym := Strict_Ada.Name_Symbol (Expr, From);
            if Sym = null then
               if T in Selection.Tree
                 and then Strict_Ada.Extended_Type
                   (Selection.Tree (T).Prefix, From) /= null
               then
                  return "the value of an object is used";
               end if;
               return "";
            elsif Sym.Kind = Operation_Sym_Kind then
               return
                 (if Is_Allowed_Call (Expr, Sym, 0) then ""
                  else "the function " & Sym_Name (Sym) & " is called");
            elsif Sym.Kind = Object_Sym_Kind
              and then Not_Null (Sym.Definition)
              and then not Is_Static_Object (Expr, Sym)
            then
               return "the value of the object " & Sym_Name (Sym)
                 & " is used";
            end if;
            return "";
         elsif T in Property.Tree then
            --  An attribute does not read its prefix
            return
              (if Ada.Strings.Fixed.Index (Subtree_Image
                 (Property.Tree (T).Property_Id), "Constraint") /= 0
               then Problem (Property.Tree (T).Operand, From, Class)
               else "");
         elsif T in Reference.Tree then
            if Not_Null (Reference.Tree (T).Key)
              and then Subtree_Image (Reference.Tree (T).Key) = "@Extend"
            then
               Sym := Strict_Ada.Type_Symbol
                 (Reference.Tree (T).Referent, From);
               if Sym /= null then
                  return
                    (if Has_Preelab (Sym, From, False, 0) then ""
                     else "there is an object of the type " & Sym_Name (Sym)
                       & ", which does not have preelaborable "
                       & "initialization");
               end if;
            end if;
            return Problem (Reference.Tree (T).Referent, From, Class);
         elsif T in Invocation.Tree then
            declare
               Call : Invocation.Tree renames Invocation.Tree (T);
            begin
               if Invocation."=" (Call.Kind, Invocation.Module_Instantiation)
               then
                  return "";
               elsif Not_Null (Call.Prefix)
                 and then Subtree_Image (Call.Prefix) = """access_to"""
               then
                  return "";  --  Nor does 'Access
               elsif Not_Null (Call.Prefix)
                 and then Tree_Ptr_Of (Call.Prefix).all in
                   Identifier.Tree | Selection.Tree | Qualified_Name.Tree
               then
                  Sym := Strict_Ada.Name_Symbol (Call.Prefix, From);
                  if Sym /= null and then Sym.Kind = Operation_Sym_Kind
                    and then Ada.Strings.Fixed.Index
                      (Sym_Name (Sym), """") = 0
                    and then Ada.Strings.Fixed.Index
                      (Sym_Name (Sym), "@") = 0
                    and then not Is_Allowed_Call
                      (Call.Prefix, Sym, Lists.Length (Call.Operands))
                  then
                     return "the function " & Sym_Name (Sym) & " is called";
                  elsif Sym /= null and then Sym.Kind = Object_Sym_Kind then
                     declare
                        Result : constant String :=
                          Problem (Call.Prefix, From, Class);
                     begin
                        if Result /= "" then
                           return Result;
                        end if;
                     end;
                  end if;
               elsif Not_Null (Call.Prefix)
                 and then Tree_Ptr_Of (Call.Prefix).all in Invocation.Tree
               then
                  declare
                     Result : constant String :=
                       Problem (Call.Prefix, From, Class);
                  begin
                     if Result /= "" then
                        return Result;
                     end if;
                  end;
               end if;
               return Check_Actuals (Call.Operands);
            end;
         end if;
         if T in Binary.Tree | Unary.Tree then
            declare
               Name : constant String := Called_Operator (T);
            begin
               if Name /= "" then
                  return "the function " & Name & " is called";
               end if;
            end;
         end if;
         return Check_Operands (T);
      end;
   end Problem;

   procedure Find_Place
     (From : Region_Ptr; Class : out Unit_Class;
      Instance : out Source_Positions.Source_Position) is
   --  If what is declared in From is elaborated together with a library unit
   --  that is pure or preelaborated, then set Class to tell which, and
   --  Instance to the position of the outermost enclosing instance, if any.
   --  Otherwise set Class to Normal.
      Region : Region_Ptr := From;
   begin
      Class := Normal;
      Instance := Source_Positions.Null_Source_Position;
      while Region /= null loop
         if Region.Kind /= Module_Region_Kind
           or else Region.Associated_Symbol = null
           or else Is_Null (Region.Associated_Symbol.Definition)
           or else Tree_Ptr_Of (Region.Associated_Symbol.Definition).all
             not in Module.Tree
         then
            return;
         end if;
         declare
            Sym : constant Sym_Ptr := Region.Associated_Symbol;
            Unit : Module.Tree renames
              Module.Tree (Tree_Ptr_Of (Sym.Definition).all);
            Is_Library_Unit : constant Boolean :=
              Region.Enclosing_Region = null
              or else Region.Enclosing_Region = Library_Region
              or else Not_Null (Parent_Name (Unit.Name));
         begin
            if Unit.Treat_As_Type
              or else (Unit.Is_Sample and then Unit.Is_Interface)
            then
               return;
            elsif Is_Library_Unit then
               Class := Class_Of (Sym);
               return;
            elsif Not_Null (Unit.Instance_Of) and then not Unit.Is_Sample
            then
               Instance := Find_Source_Pos (Unit.Name);
            end if;
         end;
         Region := Region.Enclosing_Region;
      end loop;
   end Find_Place;

   Last_Instance : Source_Positions.Source_Position :=
     Source_Positions.Null_Source_Position;
   --  The last instance for which there was something to report.  One message
   --  is enough.

   procedure Report
     (Message : String; Pos, Instance : Source_Positions.Source_Position;
      Class : Unit_Class) is
   begin
      if Instance /= Source_Positions.Null_Source_Position then
         if Instance = Last_Instance then
            return;
         end if;
         Last_Instance := Instance;
      end if;
      Sem_Error
        (Message & " when a " & Adjective (Class) & " library unit is "
         & "elaborated (RM 10.2.1)"
         & (if Instance = Source_Positions.Null_Source_Position then ""
            else ", in the instance; see line"
              & Pos.Line'Image),
         (if Instance = Source_Positions.Null_Source_Position then Pos
          else Instance));
   end Report;

   Last_Object : Source_Positions.Source_Position :=
     Source_Positions.Null_Source_Position;
   --  The last object for which there was something to report

   procedure Check_Object (T : Obj_Decl.Tree; From : Region_Ptr) is
      Name : constant String := Strings.To_String (T.Name.Str);
      Is_Hidden : constant Boolean :=
        Ada.Strings.Fixed.Index (Name, "@") /= 0;
      Class : Unit_Class;
      Instance : Source_Positions.Source_Position;
   begin
      if Units.Is_Empty or else Globals.Is_In_Library (T.Name.Source_Pos) then
         return;
      end if;
      if T.Is_Ref or else T.Name.Source_Pos = Last_Object then
         return;
      end if;
      Find_Place (From, Class, Instance);
      if Class = Normal then
         return;
      elsif Class = Pure and then not T.Is_Const and then not Is_Hidden then
         Report ("The variable " & Name & " cannot be declared",
                 T.Name.Source_Pos, Instance, Class);
      elsif Is_Null (T.Obj_Value) then
         declare
            Sym : constant Sym_Ptr :=
              (if T.Is_Const or else Is_Hidden or else Is_Null (T.Obj_Type)
               then null else Strict_Ada.Type_Symbol (T.Obj_Type, From));
         begin
            if Sym /= null and then not Has_Preelab (Sym, From, False, 0) then
               Report
                 ("The object " & Name & " cannot be declared, since its type "
                  & "does not have preelaborable initialization,",
                  T.Name.Source_Pos, Instance, Class);
            end if;
         end;
      else
         declare
            Why : constant String := Problem (T.Obj_Value, From, Class);
         begin
            if Why /= "" then
               Last_Object := T.Name.Source_Pos;
               Report
                 ((if Is_Hidden then "This"
                   else "The declaration of " & Name) & " is not allowed, "
                  & "since " & Why,
                  Find_Source_Pos (T.Obj_Value), Instance, Class);
            end if;
         end;
      end if;
   end Check_Object;

   procedure Check_Access_Types (From : Region_Ptr) is
   --  Report the access-to-variable types declared in a package that is
   --  elaborated with a pure library unit, unless their Storage_Size is 0
      Class : Unit_Class;
      Instance : Source_Positions.Source_Position;

      function Is_Access_To_Variable (Def : Optional_Tree) return Boolean is
        (Not_Null (Def)
         and then Ada.Strings.Fixed.Index
           (Subtree_Image (Def), "Access_Values") in 1 .. 15);

      function Has_No_Storage (Name : String) return Boolean is
         Size : constant Sym_Ptr := Lookup_In_Region
           (From, Strings.String_Lookup (Name & "@storage_size"));
      begin
         return Size /= null and then Not_Null (Size.Definition)
           and then Tree_Ptr_Of (Size.Definition).all in Obj_Decl.Tree
           and then Subtree_Image (Obj_Decl.Tree
             (Tree_Ptr_Of (Size.Definition).all).Obj_Value) = "0";
      end Has_No_Storage;
   begin
      Find_Place (From, Class, Instance);
      if Class /= Pure then
         return;
      end if;
      for I in 1 .. Num_Symbols_In_Region (From) loop
         declare
            Sym : constant Sym_Ptr := Nth_Symbol_In_Region (From, I);
            Name : constant String := Sym_Name (Sym);
         begin
            if Sym.Kind = Type_Sym_Kind
              and then Ada.Strings.Fixed.Index (Name, "@") = 0
              and then Not_Null (Sym.Definition)
              and then Tree_Ptr_Of (Sym.Definition).all in Type_Decl.Tree
              and then Is_Null (Type_Decl.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Formal)
              and then Type_Decl."="
                (Type_Decl.Tree
                   (Tree_Ptr_Of (Sym.Definition).all).Info.Class,
                 Type_Decl.Not_Formal)
              and then Is_Access_To_Variable
                (Type_Decl.Tree
                   (Tree_Ptr_Of (Sym.Definition).all).Type_Definition)
              and then not Has_No_Storage (Name)
            then
               Report
                 ("The access-to-variable type " & Name & " cannot be "
                  & "declared, since its Storage_Size is not zero,",
                  Sym.Source_Pos, Instance, Class);
            end if;
         end;
      end loop;
   end Check_Access_Types;

   procedure Check_Statements
     (Statements : Optional_Tree; Class : Unit_Class;
      Instance : Source_Positions.Source_Position) is

      function Is_Null_Or_Hidden (T : Trees.Tree'Class) return Boolean is
        (T in Annotation.Tree
         or else (T in Control_Stmt.Tree
          and then Control_Stmt."="
            (Control_Stmt.Tree (T).Kind, Control_Stmt.Null_Stmt))
         or else
           (T in Invocation.Tree
            and then Ada.Strings.Fixed.Index
              (Subtree_Image (Invocation.Tree (T).Prefix), "Activate") /= 0));
   begin
      if Is_Null (Statements) then
         return;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (Statements).all;
      begin
         if T in Binary.Tree
           and then Binary.Tree (T).Operator in Binary.Stmt_Ops
         then
            Check_Statements (Binary.Tree (T).Left_Operand, Class, Instance);
            if Binary."/=" (Binary.Tree (T).Operator, Binary.Handled_Stmt_Op)
            then
               Check_Statements
                 (Binary.Tree (T).Right_Operand, Class, Instance);
            end if;
         elsif not Is_Null_Or_Hidden (T) then
            Report
              ("This statement is not allowed", Find_Source_Pos (Statements),
               Instance, Class);
         end if;
      end;
   end Check_Statements;

   function Statements_In (Decl : Optional_Tree) return Optional_Tree is
   --  If Decl is the hidden function with the statements of a package body,
   --  then return them; see Move_Statements in PSC.Trees.Semantics.Instances
      Suffix : constant String := "@Elaborate";
   begin
      if Is_Null (Decl) or else Tree_Ptr_Of (Decl).all not in Operation.Tree
      then
         return Null_Optional_Tree;
      end if;
      declare
         Func : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Decl).all);
         Left : Optional_Tree;
      begin
         if Ada.Strings.Fixed.Tail
             (Subtree_Image (Func.Name), Suffix'Length) /= Suffix
           or else Is_Null (Func.Statements)
           or else Tree_Ptr_Of (Func.Statements).all not in Binary.Tree
         then
            return Null_Optional_Tree;
         end if;
         Left := Binary.Tree (Tree_Ptr_Of (Func.Statements).all).Left_Operand;
         return
           (if Not_Null (Left)
              and then Tree_Ptr_Of (Left).all in Block_Stmt.Tree
            then Block_Stmt.Tree (Tree_Ptr_Of (Left).all).Block_Body
            else Null_Optional_Tree);
      end;
   end Statements_In;

   procedure Check_Package (T : Module.Tree; Region : Region_Ptr) is
      Class : Unit_Class;
      Instance : Source_Positions.Source_Position;
   begin
      if Region = null
        or else Globals.Is_In_Library (Find_Source_Pos (T.Name))
      then
         return;
      elsif Region.Enclosing_Region = null
        or else Region.Enclosing_Region = Library_Region
        or else Not_Null (Parent_Name (T.Name))
      then
         Check_Unit (T.Name, T.Import_Clauses);
      end if;
      Check_Type_Aspects (Region);
      if Units.Is_Empty then
         return;
      end if;
      Check_Access_Types (Region);
      if not T.Is_Interface then
         Find_Place (Region, Class, Instance);
         if Class /= Normal then
            for I in 1 .. Lists.Length (T.Class_Locals) loop
               Check_Statements
                 (Statements_In (Lists.Nth_Element (T.Class_Locals, I)),
                  Class, Instance);
            end loop;
         end if;
      end if;
   end Check_Package;

end PSC.Trees.Semantics.Preelaboration;
