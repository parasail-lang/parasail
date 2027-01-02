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

with Ada.Strings.Fixed;
with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with PSC.Strings;

with PSC.Trees.Annotation;
with PSC.Trees.Assign_Stmt;
with PSC.Trees.Binary;
with PSC.Trees.Block_Stmt;
with PSC.Trees.Case_Construct;
with PSC.Trees.Compound_Stmt;
with PSC.Trees.Conditional;
with PSC.Trees.Control_Stmt;
with PSC.Trees.For_Loop_Construct;
with PSC.Trees.Identifier;
with PSC.Trees.Implements_Element;
with PSC.Trees.Invocation;
with PSC.Trees.Iterator;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Param_Decl;
with PSC.Trees.Property;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Type_Decl;
with PSC.Trees.Unary;
with PSC.Trees.While_Stmt;
with PSC.Trees.Semantics.Actual_Types;
with PSC.Trees.Semantics.Nonreturning;
with PSC.Trees.Semantics.Slice_Views;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Instances is

   use type Lists.List;

   use type Symbols.Region_Ptr;
   subtype Position is PSC.Source_Positions.Source_Position;

   type Template_Info is record
      Spec : Optional_Tree;
      Spec_Region : Symbols.Region_Ptr;
      Its_Body : Optional_Tree;
      --  This is a Module.Tree even for a generic subprogram
      Body_Region : Symbols.Region_Ptr;
      Is_Shared : Boolean := False;
   end record;

   package Template_Vectors is new Ada.Containers.Vectors
     (Positive, Template_Info);
   Templates : Template_Vectors.Vector;

   package Name_Vectors is new Ada.Containers.Indefinite_Vectors
     (Positive, String);

   function Id (Name : String; Pos : Position) return Optional_Tree is
     (Identifier.Make (Name, Pos));

   function Id_Str (OT : Optional_Tree) return String is
     (if Not_Null (OT) and then Tree_Ptr_Of (OT).all in Identifier.Tree
      then Strings.To_String (Identifier.Tree (Tree_Ptr_Of (OT).all).Str)
      else "");

   function Null_Statement (Pos : Position) return Optional_Tree is
     (Control_Stmt.Make
        (Kind => Control_Stmt.Null_Stmt,
         Applies_To => Control_Stmt.Operation_Body,
         Id => Null_Optional_Tree,
         Values => Null_Optional_Tree,
         Source_Pos => Pos));

   function Is_Relational (Name : String) return Boolean is
     (Name in """=""" | """/=""" | """<""" | """<="""
        | """>""" | """>=""");
   --  Return True for the name of an operator that is not an operation in the
   --  library

   function Is_Operator (Name : String) return Boolean is
     (Is_Relational (Name)
        or else
          Name in """+""" | """-""" | """*""" | """/""" | """**""" | """&"""
            | """and""" | """or""" | """xor""" | """not""" | """abs"""
            | """mod""" | """rem""");

   Renamer : Name_Changer := null;
   --  Called for the names to be changed if not null; see Renamed_Copy

   Local_Names : Lists.List;
   --  The identifiers declared within the tree that Renamed_Copy copies

   Inner_Names : Name_Vectors.Vector;
   --  The loop parameters and objects that are declared within the expression
   --  that Deep_Copy copies, and that are visible at the current place.  They
   --  are not marked.

   function Marked (Str : Strings.U_String) return Strings.U_String is
   --  Put a '!' on the front of Str if it is an ordinary identifier, or an
   --  operator that needs it
      Name : constant String := Strings.To_String (Str);
   begin
      if Name'Length > 0
        and then (Name (Name'First) in 'a' .. 'z' | 'A' .. 'Z'
                  or else Is_Operator (Name)
                  or else Name (Name'First) = '!'
                  or else Character'Pos (Name (Name'First)) >= 128)
        and then Name /= "null"
        and then Ada.Characters.Handling.To_Lower (Name) not in
          "true" | "false"
      then
         if Renamer /= null then
            return
              (if Name (Name'First) in '!' | '"'
                 or else
                   (for some I in 1 .. Lists.Length (Local_Names) =>
                      Id_Str (Lists.Nth_Element (Local_Names, I)) = Name)
               then Str
               else Renamer (Str));
         end if;
         return
           (if Inner_Names.Contains (Name) then Str
            else Strings.String_Lookup ('!' & Name));
      else
         return Str;
      end if;
   end Marked;

   Found_Uninitialized : Boolean := False;
   --  Set to True if Deep_Copy copies a variable without an initial value

   Found_Declaration : Boolean := False;
   --  Set to True if Deep_Copy copies the declaration of a type or package

   Noter : Name_Noter := null;
   --  Called for each identifier that Deep_Copy copies

   function Deep_Copy (OT : Optional_Tree; Mark : Boolean := False)
     return Optional_Tree is

      procedure Copy (Item : in out Optional_Tree) is
      begin
         Item := Deep_Copy (Item, Mark);
      end Copy;

      procedure Copy_As_Is (Item : in out Optional_Tree) is
      --  Used for a name that is not directly visible
      begin
         Item := Deep_Copy (Item);
      end Copy_As_Is;

      procedure Copy (List : in out Lists.List; Is_Scope : Boolean := False) is
      --  If Is_Scope, then the declarations in List are visible in the items
      --  after them, and in what follows List
         New_List : Lists.List;
         Item : Optional_Tree;
      begin
         for I in 1 .. Lists.Length (List) loop
            Item := Deep_Copy (Lists.Nth_Element (List, I), Mark);
            Lists.Append (New_List, Item);
            if not Is_Scope or else Is_Null (Item) then
               null;
            elsif Tree_Ptr_Of (Item).all in Iterator.Tree then
               Inner_Names.Append
                 (Id_Str (Iterator.Tree (Tree_Ptr_Of (Item).all).Name));
               Inner_Names.Append
                 (Id_Str (Iterator.Tree (Tree_Ptr_Of (Item).all).Key_Name));
            elsif Tree_Ptr_Of (Item).all in Obj_Decl.Tree then
               Inner_Names.Append (Strings.To_String
                 (Obj_Decl.Tree (Tree_Ptr_Of (Item).all).Name.Str));
            end if;
         end loop;
         List := New_List;
      end Copy;

      Result : Optional_Tree;
   begin
      if Is_Null (OT) then
         return OT;
      end if;

      Result := Optional (Tree_Ptr_Of (OT).all);
      declare
         T : Tree'Class renames Tree_Ptr_Of (Result).all;
      begin
         T.Sem_Info := null;
         if T in Type_Decl.Tree | Module.Tree
           or else (T in Block_Stmt.Tree
                    and then Not_Null (Block_Stmt.Tree (T).Package_Tree))
         then
            Found_Declaration := True;
         elsif T in Obj_Decl.Tree and then Is_Null (Obj_Decl.Tree (T).Obj_Value)
         then
            Found_Uninitialized := True;
         end if;
         if Renamer /= null then
            if T in Iterator.Tree then
               Lists.Append (Local_Names, Iterator.Tree (T).Name);
            elsif T in Obj_Decl.Tree then
               Lists.Append
                 (Local_Names,
                  Identifier.Make (Obj_Decl.Tree (T).Name.Str));
            elsif T in Param_Decl.Tree then
               Lists.Append (Local_Names, Param_Decl.Tree (T).Name);
            end if;
         end if;
         Copy (T.Pre_Annotation);
         Copy (T.Post_Annotation);

         if T in Compound_Stmt.Tree'Class then
            Copy_As_Is (Compound_Stmt.Tree'Class (T).Label);
            Copy (Compound_Stmt.Tree'Class (T).End_With_Values);
         end if;

         if T in Identifier.Tree then
            if Noter /= null then
               Noter (Strings.To_String (Identifier.Tree (T).Str));
            end if;
            if Mark then
               Identifier.Tree (T).Str := Marked (Identifier.Tree (T).Str);
            end if;
         elsif T in Annotation.Tree then
            Copy_As_Is (Annotation.Tree (T).Label);
            Copy (Annotation.Tree (T).Annotations);
         elsif T in Assign_Stmt.Tree then
            Copy (Assign_Stmt.Tree (T).LHS);
            Copy (Assign_Stmt.Tree (T).RHS);
         elsif T in Binary.Tree then
            Copy (Binary.Tree (T).Left_Operand);
            Copy (Binary.Tree (T).Right_Operand);
         elsif T in Block_Stmt.Tree then
            Copy (Block_Stmt.Tree (T).Block_Body);
            Copy (Block_Stmt.Tree (T).Package_Tree);
         elsif T in Case_Construct.Tree then
            Copy (Case_Construct.Tree (T).Case_Selector);
            Copy (Case_Construct.Tree (T).Case_Alt_List);
         elsif T in Conditional.Tree then
            Copy (Conditional.Tree (T).Cond);
            Copy (Conditional.Tree (T).Then_Part);
            Copy (Conditional.Tree (T).Else_Part);
         elsif T in Control_Stmt.Tree then
            Copy_As_Is (Control_Stmt.Tree (T).Id);
            Copy (Control_Stmt.Tree (T).Values);
         elsif T in For_Loop_Construct.Tree then
            declare
               Loop_Tree : For_Loop_Construct.Tree renames
                 For_Loop_Construct.Tree (T);
               Num_Names : constant Ada.Containers.Count_Type :=
                 Inner_Names.Length;
            begin
               Copy (Loop_Tree.Chunk_Spec);
               Copy (Loop_Tree.Prologue, Is_Scope => Mark);
               Copy (Loop_Tree.Iterators, Is_Scope => Mark);
               Copy (Loop_Tree.Filter);
               Copy (Loop_Tree.Loop_Body);
               Inner_Names.Set_Length (Num_Names);
            end;
         elsif T in Implements_Element.Tree then
            Copy (Implements_Element.Tree (T).For_Interfaces);
            Copy (Implements_Element.Tree (T).Elements);
         elsif T in Invocation.Tree then
            Copy (Invocation.Tree (T).Prefix);
            Copy (Invocation.Tree (T).Operands);
            Copy (Invocation.Tree (T).Extends);
         elsif T in Iterator.Tree then
            Copy_As_Is (Iterator.Tree (T).Name);
            Copy (Iterator.Tree (T).Obj_Type);
            Copy (Iterator.Tree (T).Obj_Value);
            Copy (Iterator.Tree (T).Next_Values);
            Copy (Iterator.Tree (T).While_Cond);
            Copy_As_Is (Iterator.Tree (T).Key_Name);
         elsif T in Module.Tree then
            Copy_As_Is (Module.Tree (T).Name);
            Copy (Module.Tree (T).Import_Clauses);
            Copy (Module.Tree (T).Use_Clauses);
            Copy (Module.Tree (T).Add_On_Label);
            Copy (Module.Tree (T).Module_Formals);
            Copy (Module.Tree (T).Extends_Interface);
            Copy (Module.Tree (T).Implements_Interfaces);
            Copy (Module.Tree (T).Class_Locals);
            Copy (Module.Tree (T).Module_Exports);
            Copy (Module.Tree (T).Module_New_Exports);
            Copy (Module.Tree (T).Module_Implements);
            Copy (Module.Tree (T).Instance_Of);
            Copy (Module.Tree (T).Renamed);
            Copy_As_Is (Module.Tree (T).Subprogram);
         elsif T in Obj_Decl.Tree then
            Copy (Obj_Decl.Tree (T).In_Region);
            Copy (Obj_Decl.Tree (T).Obj_Type);
            Copy (Obj_Decl.Tree (T).Obj_Value);
         elsif T in Operation.Tree then
            Copy_As_Is (Operation.Tree (T).Name);
            Copy (Operation.Tree (T).Import_Clauses);
            Copy (Operation.Tree (T).Use_Clauses);
            Copy (Operation.Tree (T).Operation_Inputs);
            Copy (Operation.Tree (T).Operation_Outputs);
            Copy (Operation.Tree (T).Global_Read_List);
            Copy (Operation.Tree (T).Global_Update_List);
            Copy (Operation.Tree (T).Preconditions);
            Copy (Operation.Tree (T).Postconditions);
            Copy (Operation.Tree (T).Op_Equiv);
            Copy (Operation.Tree (T).Op_Location);
            Copy (Operation.Tree (T).Import_Info);
            Copy (Operation.Tree (T).Dequeue_Condition);
            Copy (Operation.Tree (T).Statements);
         elsif T in Param_Decl.Tree then
            Copy_As_Is (Param_Decl.Tree (T).Name);
            Copy (Param_Decl.Tree (T).In_Region);
            Copy (Param_Decl.Tree (T).Param_Type);
            Copy (Param_Decl.Tree (T).Param_Default);
         elsif T in Property.Tree then
            Copy (Property.Tree (T).Operand);
            Copy_As_Is (Property.Tree (T).Property_Id);
         elsif T in Qualified_Name.Tree then
            Copy (Qualified_Name.Tree (T).Prefix);
            Copy_As_Is (Qualified_Name.Tree (T).Id);
         elsif T in Qualifier.Tree then
            Copy (Qualifier.Tree (T).Operand);
         elsif T in Reference.Tree then
            if Id_Str (Reference.Tree (T).Key) /= "" then
               --  This is probably the name of a parameter or component
               Copy_As_Is (Reference.Tree (T).Key);
            else
               Copy (Reference.Tree (T).Key);
            end if;
            Copy (Reference.Tree (T).Referent);
         elsif T in Selection.Tree then
            Copy (Selection.Tree (T).Prefix);
            Copy_As_Is (Selection.Tree (T).Selector);
         elsif T in Type_Decl.Tree then
            Copy_As_Is (Type_Decl.Tree (T).Name);
            Copy (Type_Decl.Tree (T).Type_Definition);
         elsif T in Unary.Tree then
            Copy (Unary.Tree (T).Operand);
         elsif T in While_Stmt.Tree then
            Copy (While_Stmt.Tree (T).While_Cond);
            Copy (While_Stmt.Tree (T).Loop_Body);
         else
            Sem_Error (T, "Internal: unexpected tree in a generic unit");
         end if;
      end;
      return Result;
   end Deep_Copy;

   function Renamed_Copy (OT : Optional_Tree; Rename : Name_Changer)
     return Optional_Tree is
      Result : Optional_Tree;
   begin
      Renamer := Rename;
      Local_Names := Lists.Empty_List;
      Result := Deep_Copy (OT, Mark => True);
      Renamer := null;
      return Result;
   exception
      when others =>
         Renamer := null;
         raise;
   end Renamed_Copy;

   function Copy_Unanalyzed (OT : Optional_Tree) return Optional_Tree is
     (Deep_Copy (OT));

   function Deep_Copy (List : Lists.List) return Lists.List is
      Result : Lists.List;
   begin
      for I in 1 .. Lists.Length (List) loop
         Lists.Append (Result, Deep_Copy (Lists.Nth_Element (List, I)));
      end loop;
      return Result;
   end Deep_Copy;

   procedure Note_Names (OT : Optional_Tree; Note : Name_Noter) is
      Ignore : Optional_Tree;
   begin
      Noter := Note;
      Ignore := Deep_Copy (OT);
      Noter := null;
   end Note_Names;

   procedure Make_Empty (Unit : in out Module.Tree) is
   begin
      Unit.Has_Formals := False;
      Unit.Module_Formals := Lists.Empty_List;
      Unit.Class_Locals := Lists.Empty_List;
      Unit.Module_Exports := Lists.Empty_List;
      Unit.Module_Implements := Lists.Empty_List;
   end Make_Empty;

   function New_Template
     (Spec : in out Module.Tree; Region : Symbols.Region_Ptr)
     return Template_Index is
   begin
      Templates.Append
        ((Spec => Optional (Tree'Class (Spec)), Spec_Region => Region,
          Its_Body => Null_Optional_Tree, Body_Region => null,
          Is_Shared => False));
      Make_Empty (Spec);
      return Template_Index (Templates.Last_Index);
   end New_Template;

   procedure Add_Body
     (Template : Template_Index; Unit : in out Module.Tree;
      Region : Symbols.Region_Ptr) is
      Info : Template_Info renames Templates (Positive (Template));
   begin
      Info.Its_Body := Optional (Tree'Class (Unit));
      Info.Body_Region := Region;
      Make_Empty (Unit);
   end Add_Body;

   procedure Add_Body
     (Template : Template_Index; Unit : in out Operation.Tree;
      Region : Symbols.Region_Ptr) is
      Info : Template_Info renames Templates (Positive (Template));
      Pos : constant Position := Operation.Find_Source_Pos (Unit);
   begin
      Info.Its_Body := Module.Make
        (Name => Unit.Name,
         Add_On_Label => Lists.Empty_List,
         Is_Interface => False,
         Is_Abstract => False,
         Is_Private => False,
         Is_Concurrent => False,
         Is_Limited => True,
         Has_Formals => False,
         Module_Formals => Lists.Empty_List,
         Extends_Interface => Null_Optional_Tree,
         Implements_Interfaces => Lists.Empty_List,
         Class_Locals => Lists.Make ((1 => Optional (Tree'Class (Unit)))),
         Module_Exports => Lists.Empty_List,
         Module_New_Exports => Lists.Empty_List,
         Module_Implements => Lists.Empty_List);
      Info.Body_Region := Region;
      declare
         Op_Copy : Operation.Tree renames Operation.Tree
           (Tree_Ptr_Of (Lists.Nth_Element
              (Module.Tree (Tree_Ptr_Of (Info.Its_Body).all).Class_Locals, 1))
                .all);
      begin
         Op_Copy.Import_Clauses := Lists.Empty_List;
         Op_Copy.Name := Id
           (Strings.Simple_Name (Subtree_Image (Unit.Name)), Pos);
      end;

      Unit.Name := Id
        (Strings.Simple_Name (Subtree_Image (Unit.Name)) & "@Body", Pos);
      Unit.Operation_Kind := Operation.Procedure_Operation;
      Unit.Operation_Inputs := Lists.Empty_List;
      Unit.Operation_Outputs := Lists.Empty_List;
      Unit.Preconditions := Null_Optional_Tree;
      Unit.Postconditions := Null_Optional_Tree;
      Unit.Is_Expression_Function := False;
      Unit.Statements := Null_Statement (Pos);
   end Add_Body;

   function Has_Body (Template : Template_Index) return Boolean is
     (Not_Null (Templates (Positive (Template)).Its_Body));

   function Name_Of_Formal (Formal : Optional_Tree) return Optional_Tree is
      T : Tree'Class renames Tree_Ptr_Of (Formal).all;
   begin
      if T in Type_Decl.Tree then
         return Type_Decl.Tree (T).Name;
      elsif T in Param_Decl.Tree then
         return Param_Decl.Tree (T).Name;
      elsif T in Operation.Tree then
         return Operation.Tree (T).Name;
      elsif T in Module.Tree then
         return Module.Tree (T).Name;
      else
         return Null_Optional_Tree;
      end if;
   end Name_Of_Formal;

   function Is_Dereference (Name : Optional_Tree) return Boolean is
     (Not_Null (Name)
      and then Tree_Ptr_Of (Name).all in Invocation.Tree
      and then Id_Str (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix) in
        """deref""" | "!""deref"""
      and then Lists.Length
        (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands) = 1);

   function Renaming_Of_Dereference (Decl, Renamed : Optional_Tree)
     return Lists.List is
      Op : Operation.Tree renames Operation.Tree (Tree_Ptr_Of (Decl).all);
      Pos : constant Position := Find_Source_Pos (Renamed);
      Name : constant String := Id_Str (Op.Name);

      function Number (N : Integer) return String is
        (Ada.Strings.Fixed.Trim (Integer'Image (N), Ada.Strings.Both));

      Value_Name : constant String :=
        (if Is_Operator (Name) then Name (Name'First + 1 .. Name'Last - 1)
         else Name) & "@Value" & Number (Integer (Pos.Line)) & "_"
        & Number (Integer (Pos.Col));
      --  A subprogram of this name can be overloaded
      Profile : constant Optional_Tree := Deep_Copy (Decl);
      Inputs : Lists.List;
   begin
      Inputs := Operation.Tree (Tree_Ptr_Of (Profile).all).Operation_Inputs;
      for I in 1 .. Lists.Length (Inputs) loop
         Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element (Inputs, I)).all)
           .Param_Default := Null_Optional_Tree;
      end loop;
      Op.Op_Equiv := Id (Value_Name, Pos);
      Op.Is_Def := True;
      Make_Body_Of_Renaming (Decl);
      return Lists.Make
        ((Type_Decl.Make
            (Name => Id (Value_Name & "@Type", Pos),
             Is_New_Type => False,
             Type_Definition => Operation.Make
               (Name => Null_Optional_Tree,
                Operation_Kind =>
                  (if Lists.Is_Empty (Op.Operation_Outputs)
                   then Operation.Proc_Type_Specifier
                   else Operation.Func_Type_Specifier),
                Operation_Inputs => Inputs,
                Operation_Outputs => Operation.Tree
                  (Tree_Ptr_Of (Profile).all).Operation_Outputs,
                Preconditions => Null_Optional_Tree,
                Postconditions => Null_Optional_Tree)),
          Obj_Decl.Make
            (Name => Identifier.Tree (Tree_Ptr_Of (Id (Value_Name, Pos)).all),
             Is_Var => False,
             Is_Const => True,
             Is_Ref => False,
             Is_Optional => False,
             Obj_Type => Qualifier.Qualify
               (Qualifiers => (Qualifier.Is_Not_Null => True, others => False),
                Operand => Id (Value_Name & "@Type", Pos)),
             Obj_Value => Lists.Nth_Element
               (Invocation.Tree (Tree_Ptr_Of (Renamed).all).Operands, 1)),
          Decl));
   end Renaming_Of_Dereference;

   function Operator_Renaming (Decl, Renamed : Optional_Tree)
     return Optional_Tree is
      Simple : constant String :=
        (if Tree_Ptr_Of (Renamed).all in Selection.Tree
         then Id_Str (Selection.Tree (Tree_Ptr_Of (Renamed).all).Selector)
         else Id_Str (Renamed));
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Decl).all);

      function Needs_Function (Name : String) return Boolean is
      --  The type of the exponent is another one in the library, and the
      --  operators for arrays need the array type
        (Is_Relational (Name)
         or else Name in """**""" | """&""" | """and""" | """or""" | """xor"""
           | """not""");

      function Param (N : Positive) return Optional_Tree is
        (Id (Subtree_Image (Param_Decl.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Op.Operation_Inputs, N)).all).Name),
             Find_Source_Pos (Renamed)));

      function Runtime_Call (Name : String; Arg : Optional_Tree)
        return Optional_Tree is
      --  Return Standard."Name" (Arg)
        (Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Qualified_Name.Make
              (Prefix => Id ("Standard", Find_Source_Pos (Renamed)),
               Id => Id ('"' & Name & '"', Find_Source_Pos (Renamed))),
            Operands => Lists.Make ((1 => Arg)),
            Source_Pos => Find_Source_Pos (Renamed)));

      function Attribute return String is
        (if Tree_Ptr_Of (Renamed).all in Property.Tree
         then Ada.Characters.Handling.To_Lower (Id_Str (Property.Tree
           (Tree_Ptr_Of (Renamed).all).Property_Id))
         else "");
   begin
      if Attribute'Length > 1 and then Attribute (Attribute'First) = '@'
        and then not Lists.Is_Empty (Op.Operation_Outputs)
      then
         --  T'Value converts from String to Univ_String, as in
         --  the parser's Expand_Attribute; T'Succ has several interpretations
         declare
            Args : Lists.List;
            Result : Optional_Tree;
         begin
            for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
               Lists.Append
                 (Args, (if Attribute = "@value"
                         then Runtime_Call ("value_arg", Param (I))
                         else Param (I)));
            end loop;
            Result := Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Renamed,
               Operands => Args,
               Source_Pos => Find_Source_Pos (Renamed));
            Op.Op_Equiv := Null_Optional_Tree;
            Op.Is_Def := True;
            Op.Is_Expression_Function := True;
            Op.Statements := Invocation.Make
              (Kind => Invocation.Class_Aggregate,
               Prefix => Null_Optional_Tree,
               Operands => Lists.Make ((1 => Result)),
               Source_Pos => Find_Source_Pos (Renamed));
            return Decl;
         end;
      elsif (Simple'Length > 0 and then
          Needs_Function
            (if Simple (Simple'First) = '!'
             then Simple (Simple'First + 1 .. Simple'Last) else Simple))
        and then not Lists.Is_Empty (Op.Operation_Outputs)
        and then Lists.Length (Op.Operation_Inputs) in 1 .. 2
      then
         Op.Op_Equiv := Null_Optional_Tree;
         Op.Is_Def := True;
         Op.Is_Expression_Function := True;
         Op.Statements := Invocation.Make
           (Kind => Invocation.Class_Aggregate,
            Prefix => Null_Optional_Tree,
            Operands => Lists.Make ((1 => Invocation.Make
              (Kind => Invocation.Operation_Call,
               Prefix => Renamed,
               Operands =>
                 (if Lists.Length (Op.Operation_Inputs) = 1
                  then Lists.Make ((1 => Param (1)))
                  else Lists.Make ((Param (1), Param (2)))),
               Source_Pos => Find_Source_Pos (Renamed)))),
            Source_Pos => Find_Source_Pos (Renamed));
         return Decl;
      end if;
      if Attribute in "@read" | "@write" | "@output"
        and then Lists.Length (Op.Operation_Inputs) = 2
      then
         Op.Op_Equiv := Null_Optional_Tree;
         Op.Is_Def := True;
         Op.Statements := Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Renamed,
            Operands => Lists.Make ((Param (1), Param (2))),
            Source_Pos => Find_Source_Pos (Renamed));
         return Decl;
      end if;
      return Operation.Add_Op_Equiv (Decl, Renamed);
   end Operator_Renaming;

   procedure Make_Body_Of_Renaming (Decl : Optional_Tree) is
      Op : Operation.Tree renames Operation.Tree (Tree_Ptr_Of (Decl).all);
      Pos : constant Source_Positions.Source_Position :=
        Find_Source_Pos (Op.Op_Equiv);
      Args : Lists.List;
      Call : Optional_Tree;
   begin
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         Lists.Append
           (Args, Id (Subtree_Image (Param_Decl.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Op.Operation_Inputs, I)).all).Name), Pos));
      end loop;
      Call := Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Op.Op_Equiv,
         Operands => Args,
         Source_Pos => Pos);
      Op.Op_Equiv := Null_Optional_Tree;
      Op.Is_Renaming_As_Body := True;
      if Lists.Is_Empty (Op.Operation_Outputs) then
         Op.Statements := Call;
      else
         Op.Is_Expression_Function := True;
         Op.Statements := Invocation.Make
           (Kind => Invocation.Class_Aggregate,
            Prefix => Null_Optional_Tree,
            Operands => Lists.Make ((1 => Call)),
            Source_Pos => Pos);
      end if;
   end Make_Body_Of_Renaming;

   function Is_Box (OT : Optional_Tree) return Boolean is
   --  Return True for "<>", which is a range without bounds in ada_strict.y
     (Tree_Ptr_Of (OT).all in Binary.Tree
      and then Is_Null (Binary.Tree (Tree_Ptr_Of (OT).all).Left_Operand)
      and then Is_Null (Binary.Tree (Tree_Ptr_Of (OT).all).Right_Operand));

   function Bind
     (Formal, Actual, Instance : Optional_Tree; Is_Missing : out Boolean;
      Before : in out Lists.List) return Optional_Tree is
   --  Return the declaration that gives the formal parameter its meaning.
   --  Actual is null if there is none.  Append what has to be declared in
   --  front of it to Before.
      T : Tree'Class renames Tree_Ptr_Of (Formal).all;
      Value : Optional_Tree := Deep_Copy
        (Actual, Mark => Is_Null (Actual)
           or else T in Operation.Tree
           or else Tree_Ptr_Of (Actual).all not in Identifier.Tree
           or else not Is_Operator (Id_Str (Actual)));
      --  "+" is a string if the formal is an object
      Default : Optional_Tree;
   begin
      Is_Missing := False;
      if T in Type_Decl.Tree then
         if Is_Null (Value) then
            --  Its names are those of the generic unit
            Default := Type_Decl.Tree (T).Default;
            Value := Deep_Copy (Default);
         end if;
         if Not_Null (Value) then
            if Tree_Ptr_Of (Value).all in Property.Tree
              and then Id_Str (Property.Tree
                (Tree_Ptr_Of (Value).all).Property_Id) = "@Class"
            then
               Value := Qualifier.Qualify
                 (Qualifiers =>
                    (Qualifier.Is_Polymorphic => True, others => False),
                  Operand => Property.Tree (Tree_Ptr_Of (Value).all).Operand);
            elsif Tree_Ptr_Of (Value).all in Property.Tree
              and then Ada.Characters.Handling.To_Lower (Id_Str (Property.Tree
                (Tree_Ptr_Of (Value).all).Property_Id)) = "@base"
            then
               --  TBD: This should be the unconstrained subtype
               Value := Property.Tree (Tree_Ptr_Of (Value).all).Operand;
            end if;
            return Result : constant Optional_Tree := Type_Decl.Make
              (Name => Deep_Copy (Type_Decl.Tree (T).Name),
               Is_New_Type => False,
               Type_Definition => Value)
            do
               --  This is the aspect Nonblocking; see Formal_Type
               Tree_Ptr_Of (Result).Post_Annotation := T.Post_Annotation;
               Type_Decl.Tree (Tree_Ptr_Of (Result).all).Formal := Formal;
               Type_Decl.Tree (Tree_Ptr_Of (Result).all).Default := Default;
               Type_Decl.Tree (Tree_Ptr_Of (Result).all).Is_Incomplete :=
                 Type_Decl.Tree (T).Is_Incomplete;
            end return;
         end if;

      elsif T in Module.Tree then
         if Not_Null (Value) then
            declare
               Result : constant Optional_Tree := Deep_Copy (Formal);
            begin
               Module.Tree (Tree_Ptr_Of (Result).all).Renamed := Value;
               return Result;
            end;
         end if;

      elsif T in Param_Decl.Tree then
         declare
            Param : Param_Decl.Tree renames Param_Decl.Tree (T);
            Is_Var : constant Boolean :=
              Param.Kind in Param_Decl.Var_Param | Param_Decl.Ref_Var_Param;
         begin
            if Is_Null (Value) then
               Value := Deep_Copy (Param.Param_Default);
            end if;
            if Not_Null (Value) then
               return Result : constant Optional_Tree := Obj_Decl.Make
                 (Name => Identifier.Tree (Tree_Ptr_Of (Param.Name).all),
                  Is_Var => False,
                  Is_Const => not Is_Var,
                  Is_Ref => Is_Var,
                  Is_Optional => False,
                  Obj_Type => Deep_Copy (Param.Param_Type),
                  Obj_Value => Value)
               do
                  if Is_Var then
                     Obj_Decl.Tree (Tree_Ptr_Of (Result).all)
                       .Is_Generic_Formal := True;
                     Obj_Decl.Tree (Tree_Ptr_Of (Result).all)
                       .Constrained_Aspect := Param.Constrained_Aspect;
                  end if;
               end return;
            end if;
         end;

      elsif T in Operation.Tree then
         declare
            Result : constant Optional_Tree := Deep_Copy (Formal);
            Op : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Result).all);
         begin
            if Is_Null (Value) then
               Value := Op.Op_Equiv;
               if Id_Str (Value) = "<>" then
                  Value := Deep_Copy (Op.Name, Mark => True);
               end if;
            end if;
            Op.Op_Equiv := Null_Optional_Tree;
            Op.Is_Formal := True;
            Op.Is_Generic_Formal := True;
            if Not_Null (Value)
              and then Tree_Ptr_Of (Value).all in Control_Stmt.Tree
            then
               --  The default is "null"
               Op.Is_Def := True;
               Op.Statements := Value;
               return Result;
            elsif Is_Dereference (Value) then
               declare
                  Decls : constant Lists.List :=
                    Renaming_Of_Dereference (Result, Value);
               begin
                  for I in 1 .. Lists.Length (Decls) - 1 loop
                     Lists.Append (Before, Lists.Nth_Element (Decls, I));
                  end loop;
               end;
               return Result;
            elsif Not_Null (Value) then
               Value := Operator_Renaming (Result, Value);
               if Op.Has_Contract
                 and then Not_Null (Operation.Tree
                   (Tree_Ptr_Of (Value).all).Op_Equiv)
               then
                  --  The checks are made in addition to those of the actual
                  --  subprogram, RM 6.1.1 (41/5)
                  Operation.Tree (Tree_Ptr_Of (Value).all).Is_Def := True;
                  Make_Body_Of_Renaming (Value);
               end if;
               return Value;
            end if;
         end;
      end if;

      --  Do not hide the errors that only the second pass finds
      Strict_Ada.Add_Late_Error
        (Instance, "Missing actual for generic formal " &
         Subtree_Image (Name_Of_Formal (Formal)));
      Is_Missing := True;
      return Null_Optional_Tree;
   end Bind;

   function Any_Value (Of_Type : Optional_Tree) return Optional_Tree is
   --  Return an expression of the type, which is never evaluated
      Pos : constant Position := Find_Source_Pos (Of_Type);
   begin
      return Invocation.Make
        (Kind => Invocation.Operation_Call,
         Prefix => Qualified_Name.Make
           (Prefix => Invocation.Make
              (Kind => Invocation.Module_Instantiation,
               Prefix => Qualified_Name.Make
                 (Prefix => Qualified_Name.Make
                    (Prefix => Id ("A2X", Pos), Id => Id ("Core", Pos)),
                  Id => Id ("Sample_Values", Pos)),
               Operands => Lists.Make ((1 => Deep_Copy (Of_Type))),
               Source_Pos => Pos),
            Id => Id ("""any""", Pos)),
         Operands => Lists.Empty_List,
         Source_Pos => Pos);
   end Any_Value;

   function Is_Any_Value (Value : Optional_Tree) return Boolean is
      Prefix : Optional_Tree;
   begin
      if Is_Null (Value) or else Tree_Ptr_Of (Value).all not in Invocation.Tree
      then
         return False;
      end if;
      Prefix := Invocation.Tree (Tree_Ptr_Of (Value).all).Prefix;
      return Not_Null (Prefix)
        and then Tree_Ptr_Of (Prefix).all in Qualified_Name.Tree
        and then Subtree_Image
          (Qualified_Name.Tree (Tree_Ptr_Of (Prefix).all).Id) = """any""";
   end Is_Any_Value;

   function Sample_Of (Formal : Optional_Tree) return Lists.List is
   --  Return the declarations that take the place of an actual parameter when
   --  the generic unit itself is analyzed
      T : Tree'Class renames Tree_Ptr_Of (Formal).all;
      Result : Lists.List;
   begin
      if T in Type_Decl.Tree then
         --  See Formal_Type in ada_strict.y
         return Deep_Copy (Module.Tree
           (Tree_Ptr_Of (Type_Decl.Tree (T).Type_Definition).all)
             .Module_Exports);

      elsif T in Module.Tree then
         Lists.Append (Result, Deep_Copy (Formal));
         declare
            Unit : Module.Tree renames
              Module.Tree (Tree_Ptr_Of (Lists.Nth_Element (Result, 1)).all);
         begin
            Unit.Instance_Of := Unit.Renamed;
            Unit.Renamed := Null_Optional_Tree;
            Unit.Is_Sample := True;
         end;

      elsif T in Param_Decl.Tree then
         declare
            Param : Param_Decl.Tree renames Param_Decl.Tree (T);
            Is_Var : constant Boolean :=
              Param.Kind in Param_Decl.Var_Param | Param_Decl.Ref_Var_Param;
         begin
            Lists.Append (Result, Obj_Decl.Make
              (Name => Identifier.Tree (Tree_Ptr_Of (Param.Name).all),
               Is_Var => Is_Var,
               Is_Const => not Is_Var,
               Is_Ref => False,
               Is_Optional => False,
               Obj_Type => Deep_Copy (Param.Param_Type),
               Obj_Value =>
                 (if Not_Null (Param.Param_Default)
                  then Deep_Copy (Param.Param_Default)
                  else Any_Value (Param.Param_Type))));
            Obj_Decl.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Result, 1)).all)
                .Is_Generic_Formal := True;
            Obj_Decl.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Result, 1)).all)
                .Constrained_Aspect := Param.Constrained_Aspect;
         end;

      elsif T in Operation.Tree then
         Lists.Append (Result, Deep_Copy (Formal));
         declare
            Op : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Lists.Nth_Element (Result, 1)).all);
         begin
            Op.Op_Equiv := Null_Optional_Tree;
            --  It is visible if this is a formal package with "<>"
            Op.Is_Formal := False;
            Op.Is_Generic_Formal := True;
         end;
      end if;
      return Result;
   end Sample_Of;

   function Make_Sample (Template : Template_Index; Is_Interface : Boolean)
     return Optional_Tree is
      Info : constant Template_Info := Templates (Positive (Template));
      Name : constant Optional_Tree :=
        Module.Tree (Tree_Ptr_Of (Info.Spec).all).Name;
      Pos : constant Position := Find_Source_Pos (Name);
      Simple : constant Optional_Tree :=
        Id (Strings.Simple_Name (Subtree_Image (Name)) & "@Sample", Pos);
      Result : constant Optional_Tree := Module.Make
        (Name =>
           (if Is_Null (Prefix (Name)) then Simple
            else Qualified_Name.Make
              (Prefix => Deep_Copy (Prefix (Name)), Id => Simple)),
         Add_On_Label => Lists.Empty_List,
         Is_Interface => Is_Interface,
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
      Unit : Module.Tree renames Module.Tree (Tree_Ptr_Of (Result).all);
   begin
      Unit.Instance_Of := Deep_Copy (Name);
      Unit.Is_Sample := True;
      Unit.Template := Natural (Template);
      --  A library unit needs its context clause
      Unit.Import_Clauses := Module.Tree
        (Tree_Ptr_Of (if Is_Interface then Info.Spec else Info.Its_Body).all)
          .Import_Clauses;
      return Result;
   end Make_Sample;

   function Condition_Functions (Formal : Type_Decl.Tree) return Lists.List is
   --  Return what Declare_Formal_Condition in ada_strict.y has declared
     (Module.Tree (Tree_Ptr_Of (Formal.Type_Definition).all).Class_Locals);

   procedure Expand_Spec
     (Template : Template_Index; Unit : in out Module.Tree;
      Is_Whole_Sample : Boolean; Parent : out Symbols.Region_Ptr) is

      Info : constant Template_Info := Templates (Positive (Template));
      Spec : Module.Tree renames
        Module.Tree (Tree_Ptr_Of (Info.Spec).all);
      Actuals : constant Lists.List :=
        (if Tree_Ptr_Of (Unit.Instance_Of).all in Invocation.Tree
         then Invocation.Tree (Tree_Ptr_Of (Unit.Instance_Of).all).Operands
         else Lists.Empty_List);
      Used : array (1 .. Lists.Length (Actuals)) of Boolean :=
        (others => False);
      Result : Lists.List;
      Own_Aspects : Lists.List;

      function Actual_For (Formal : Optional_Tree; Position : Positive)
        return Optional_Tree is
         Name : constant Optional_Tree := Name_Of_Formal (Formal);
      begin
         for I in Used'Range loop
            declare
               Actual : constant Optional_Tree :=
                 Lists.Nth_Element (Actuals, I);
            begin
               if Tree_Ptr_Of (Actual).all in Reference.Tree then
                  if not Used (I)
                    and then Subtree_Image
                      (Reference.Tree (Tree_Ptr_Of (Actual).all).Key) =
                      Subtree_Image (Name)
                  then
                     Used (I) := True;
                     return
                       Reference.Tree (Tree_Ptr_Of (Actual).all).Referent;
                  end if;
               elsif I = Position then
                  Used (I) := True;
                  return Actual;
               end if;
            end;
         end loop;
         return Null_Optional_Tree;
      end Actual_For;

      procedure Name_Subprogram_Type (Decl : Optional_Tree) is
      --  If Decl is an object of an anonymous access-to-subprogram type, then
      --  declare the type
         T : Tree'Class renames Tree_Ptr_Of (Decl).all;
         Mark : Optional_Tree;
         Excludes_Null : Boolean;
      begin
         if T in Obj_Decl.Tree
           and then Not_Null (Obj_Decl.Tree (T).Obj_Type)
         then
            Excludes_Null := Qualifier.Qualifiers
              (Obj_Decl.Tree (T).Obj_Type) (Qualifier.Is_Not_Null);
            Mark := Qualifier.Unqualified_Tree (Obj_Decl.Tree (T).Obj_Type);
            if Tree_Ptr_Of (Mark).all in Operation.Tree then
               Obj_Decl.Tree (T).Obj_Type := Id
                 (Strings.To_String (Obj_Decl.Tree (T).Name.Str) & "@Type",
                  Obj_Decl.Tree (T).Name.Source_Pos);
               Lists.Append (Result, Type_Decl.Make
                 (Name => Deep_Copy (Obj_Decl.Tree (T).Obj_Type),
                  Is_New_Type => False,
                  Type_Definition => Mark));
               if Excludes_Null then
                  Obj_Decl.Tree (T).Obj_Type := Qualifier.Qualify
                    (Qualifiers =>
                       (Qualifier.Is_Not_Null => True, others => False),
                     Operand => Obj_Decl.Tree (T).Obj_Type);
               end if;
            end if;
         end if;
      end Name_Subprogram_Type;

      function Is_Others (Actual : Optional_Tree) return Boolean is
      --  Return True for "others => <>"; "others" is a full range
        (Tree_Ptr_Of (Actual).all in Reference.Tree
         and then Is_Box (Reference.Tree (Tree_Ptr_Of (Actual).all).Key));

      Others_Are_Open : constant Boolean := Unit.Is_Sample
        and then
          (Is_Whole_Sample
           or else (Used'Length = 1
                    and then Is_Box (Lists.Nth_Element (Actuals, 1)))
           or else (for some I in Used'Range =>
                      Is_Others (Lists.Nth_Element (Actuals, I))));
      --  True if any actual parameter will do where none is given: this is the
      --  sample of a generic unit, or a formal package with "(<>)" or
      --  "others => <>".  Otherwise the defaults are used, RM 12.7 (5/2).

      Conditions : Lists.List;
      --  The functions for Default_Initial_Condition of formal types

      Type_Is_Missing : Boolean := False;
      --  True if there is no actual type for some formal type
   begin
      Parent := Info.Spec_Region;
      for I in 1 .. Lists.Length (Spec.Use_Clauses) loop
         --  These come first, since they can apply to the formal parameters.
         --  The package can be a formal one, since its name is looked up when
         --  the clause is needed.
         declare
            Clause : constant Optional_Tree := Annotation.Make
              (Lists.Make ((1 => Deep_Copy
                 (Lists.Nth_Element (Spec.Use_Clauses, I)))));
         begin
            Annotation.Tree (Tree_Ptr_Of (Clause).all).Is_Use_Clause := True;
            Lists.Append (Result, Clause);
         end;
      end loop;
      for I in 1 .. Lists.Length (Spec.Module_Formals) loop
         declare
            Formal : constant Optional_Tree :=
              Lists.Nth_Element (Spec.Module_Formals, I);
            Actual : constant Optional_Tree := Actual_For (Formal, I);
            Binding : Optional_Tree;
            Is_Missing : Boolean;
         begin
            if Tree_Ptr_Of (Formal).all in Type_Decl.Tree then
               Lists.Append (Conditions, Deep_Copy (Condition_Functions
                 (Type_Decl.Tree (Tree_Ptr_Of (Formal).all))));
            end if;
            if Unit.Is_Sample
              and then
                (if Is_Null (Actual) then Others_Are_Open
                 else Is_Box (Actual))
            then
               declare
                  Sample : constant Lists.List := Sample_Of (Formal);
                  Num : Natural;
               begin
                  for J in 1 .. Lists.Length (Sample) loop
                     Num := Lists.Length (Result);
                     Name_Subprogram_Type (Lists.Nth_Element (Sample, J));
                     if Lists.Length (Result) > Num then
                        --  Now it can be the actual of an instance
                        declare
                           Obj : Obj_Decl.Tree renames Obj_Decl.Tree
                             (Tree_Ptr_Of (Lists.Nth_Element (Sample, J)).all);
                        begin
                           Obj.Obj_Value := Any_Value (Obj.Obj_Type);
                        end;
                     end if;
                     Lists.Append (Result, Lists.Nth_Element (Sample, J));
                  end loop;
                  if Is_Whole_Sample
                    and then Tree_Ptr_Of (Formal).all in Type_Decl.Tree
                    and then Not_Null (Type_Decl.Tree
                      (Tree_Ptr_Of (Formal).all).Default)
                  then
                     --  Check the default, RM 12.5 (7.1/5), as if it were
                     --  the actual type.  Earlier formal types are samples.
                     Binding :=
                       Bind (Formal, Null_Optional_Tree, Unit.Instance_Of,
                             Is_Missing, Before => Result);
                     Type_Decl.Tree (Tree_Ptr_Of (Binding).all).Name := Id
                       (Subtree_Image (Name_Of_Formal (Formal))
                          & Actual_Types.Default_Suffix,
                        Find_Source_Pos (Type_Decl.Tree
                          (Tree_Ptr_Of (Formal).all).Default));
                     Lists.Append (Result, Binding);
                  end if;
               end;
            else
               Binding :=
                 Bind (Formal, Actual, Unit.Instance_Of, Is_Missing,
                       Before => Result);
               if Is_Missing then
                  --  Go on as if it were there
                  if Tree_Ptr_Of (Formal).all in Type_Decl.Tree then
                     Type_Is_Missing := True;
                  end if;
                  declare
                     Sample : constant Lists.List := Sample_Of (Formal);
                  begin
                     for J in 1 .. Lists.Length (Sample) loop
                        Lists.Append (Result, Lists.Nth_Element (Sample, J));
                     end loop;
                  end;
               elsif Not_Null (Binding)
                 and then Tree_Ptr_Of (Binding).all in Obj_Decl.Tree
                 and then Obj_Decl.Tree (Tree_Ptr_Of (Binding).all).Is_Ref
                 and then Slice_Views.Is_Slice
                   (Obj_Decl.Tree (Tree_Ptr_Of (Binding).all).Obj_Value)
               then
                  --  A slice for a formal object of mode "in out"
                  declare
                     Decls : constant Lists.List := Slice_Views.Declarations
                       (Name_Of_Formal (Formal),
                        Obj_Decl.Tree (Tree_Ptr_Of (Binding).all).Obj_Type,
                        Obj_Decl.Tree (Tree_Ptr_Of (Binding).all).Obj_Value);
                  begin
                     for J in 1 .. Lists.Length (Decls) loop
                        Lists.Append (Result, Lists.Nth_Element (Decls, J));
                     end loop;
                  end;
               elsif Not_Null (Binding) then
                  Name_Subprogram_Type (Binding);
                  Lists.Append (Result, Binding);
               end if;
            end if;
         end;
      end loop;
      for I in Used'Range loop
         if not Used (I) and then not Unit.Is_Sample then
            Sem_Error
              (Lists.Nth_Element (Actuals, I),
               "There is no such generic formal parameter");
         end if;
      end loop;
      if Type_Is_Missing then
         --  The other types need not match what stands for the missing one
         for I in 1 .. Lists.Length (Result) loop
            if Tree_Ptr_Of (Lists.Nth_Element (Result, I)).all in
              Type_Decl.Tree
            then
               Type_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Result, I)).all).Formal :=
                    Null_Optional_Tree;
            end if;
         end loop;
      end if;
      if not Unit.Is_Sample then
         --  Those of a formal package are visible, RM 12.7 (10)
         for I in 1 .. Lists.Length (Result) loop
            if Not_Null (Lists.Nth_Element (Result, I)) then
               Tree_Ptr_Of (Lists.Nth_Element (Result, I)).Is_Formal_Param :=
                 True;
            end if;
         end loop;
      end if;
      Lists.Append (Result, Conditions);
      Lists.Append (Result, Deep_Copy (Spec.Module_Exports));
      Unit.Module_Exports := Result;
      Own_Aspects := Unit.Aspects;
      Unit.Aspects := Deep_Copy (Module.Tree
        (Tree_Ptr_Of (Info.Spec).all).Aspects);
      Unit.Module_Implements := Deep_Copy (Spec.Module_Implements);
      Unit.Generic_Place := Spec.Place;
      if Not_Null (Unit.Subprogram) and then not Lists.Is_Empty (Result)
        and then Not_Null (Lists.Nth_Element (Result, Lists.Length (Result)))
      then
         Tree_Ptr_Of (Lists.Nth_Element (Result, Lists.Length (Result))).Place
           := Visible_Part;
         --  as in an instance of a generic package
         if Tree_Ptr_Of (Lists.Nth_Element (Result, Lists.Length (Result)))
             .all in Operation.Tree
         then
            for I in 1 .. Lists.Length (Own_Aspects) loop
               --  This can only be No_Return
               Lists.Append
                 (Operation.Tree (Tree_Ptr_Of (Lists.Nth_Element
                    (Result, Lists.Length (Result))).all).Aspects,
                  Reference.Make
                    (Key => Identifier.Make
                       (Nonreturning.Instance_Mark,
                        Find_Source_Pos (Lists.Nth_Element (Own_Aspects, I))),
                     Referent => Reference.Tree (Tree_Ptr_Of
                       (Lists.Nth_Element (Own_Aspects, I)).all).Referent));
            end loop;
         end if;
      end if;
   end Expand_Spec;

   procedure Expand_Body
     (Template : Template_Index; Unit : in out Module.Tree;
      Parent : out Symbols.Region_Ptr) is
      Info : constant Template_Info := Templates (Positive (Template));
   begin
      if Is_Null (Info.Its_Body) then
         Parent := Info.Spec_Region;
         return;
      end if;
      declare
         Its_Body : Module.Tree renames
           Module.Tree (Tree_Ptr_Of (Info.Its_Body).all);
      begin
         Parent := Info.Body_Region;
         Unit.Class_Locals := Deep_Copy (Its_Body.Class_Locals);
         Unit.Module_Implements := Deep_Copy (Its_Body.Module_Implements);
      end;
   end Expand_Body;

   function Why_Not_Shared (Template : Template_Index) return String is
      Info : Template_Info renames Templates (Positive (Template));
      Spec : Module.Tree renames
        Module.Tree (Tree_Ptr_Of (Info.Spec).all);

      function Formal_Problem (Formal : Optional_Tree) return String is
         T : Tree'Class renames Tree_Ptr_Of (Formal).all;
      begin
         if T in Type_Decl.Tree then
            return
              (if not Lists.Is_Empty (Condition_Functions (Type_Decl.Tree (T)))
               then "Default_Initial_Condition of a formal type"
               elsif Subtree_Image (Module.Tree (Tree_Ptr_Of
                 (Type_Decl.Tree (T).Type_Definition).all).Name) = "@Private"
               then "" else "formal type that is not just private");
         elsif T in Param_Decl.Tree then
            return
              (if Param_Decl.Tree (T).Kind in Param_Decl.Default_Param
               then "" else "formal in out object");
         else
            return (if T in Operation.Tree then "" else "formal package");
         end if;
      end Formal_Problem;

      function Item_Problem (OT : Optional_Tree) return String is
      --  OT is declared in the package
        (if Is_Null (OT) or else Tree_Ptr_Of (OT).all in Operation.Tree
         then ""
         elsif Tree_Ptr_Of (OT).all in Obj_Decl.Tree
         then (if Obj_Decl.Tree (Tree_Ptr_Of (OT).all).Is_Var
               then "variable" else "constant")
         elsif Tree_Ptr_Of (OT).all in Type_Decl.Tree then "type"
         elsif Tree_Ptr_Of (OT).all in Module.Tree then "nested package"
         elsif Tree_Ptr_Of (OT).all in Annotation.Tree
           and then Annotation.Tree (Tree_Ptr_Of (OT).all).Is_Use_Clause
         then ""
         else "other declaration");

      function List_Problem (Items : Lists.List; Place : String)
        return String is
      begin
         for I in 1 .. Lists.Length (Items) loop
            declare
               Problem : constant String :=
                 Item_Problem (Lists.Nth_Element (Items, I));
            begin
               if Problem /= "" then
                  return Problem & Place;
               end if;
            end;
         end loop;
         return "";
      end List_Problem;
   begin
      if Is_Null (Info.Its_Body) then
         return "no body";
      elsif Tree_Ptr_Of (Spec.Name).all not in Identifier.Tree then
         --  TBD: A child unit is a module within another
         return "child unit";
      end if;
      for I in 1 .. Lists.Length (Spec.Module_Formals) loop
         declare
            Problem : constant String :=
              Formal_Problem (Lists.Nth_Element (Spec.Module_Formals, I));
         begin
            if Problem /= "" then
               return Problem;
            end if;
         end;
      end loop;
      declare
         Its_Body : Module.Tree renames
           Module.Tree (Tree_Ptr_Of (Info.Its_Body).all);
         In_Spec : constant String :=
           List_Problem (Spec.Module_Exports, " in the declaration");
         In_Body : constant String :=
           List_Problem (Its_Body.Class_Locals, " in the body");
         Ignore : Lists.List;
      begin
         if In_Spec /= "" then
            return In_Spec;
         elsif In_Body /= "" then
            return In_Body;
         elsif not Lists.Is_Empty (Spec.Module_Implements) then
            return "private part";
         elsif not Lists.Is_Empty (Its_Body.Module_Implements) then
            return "statements in the body";
         end if;
         Found_Declaration := False;
         Ignore := Deep_Copy (Its_Body.Class_Locals);
         return
           (if Found_Declaration then "type or package in a subprogram"
            else "");
      end;
   end Why_Not_Shared;

   function Spec_Region (Template : Template_Index) return Symbols.Region_Ptr
     is (Templates (Positive (Template)).Spec_Region);

   function Body_Region (Template : Template_Index) return Symbols.Region_Ptr
     is (Templates (Positive (Template)).Body_Region);

   function Unit_Name (Template : Template_Index) return String is
     (Subtree_Image (Module.Tree (Tree_Ptr_Of
        (Templates (Positive (Template)).Spec).all).Name));

   function Exports (Template : Template_Index) return Lists.List is
     (if Template = No_Template then Lists.Empty_List
      else Module.Tree (Tree_Ptr_Of
        (Templates (Positive (Template)).Spec).all).Module_Exports);

   function Formals (Template : Template_Index) return Lists.List is
     (Module.Tree (Tree_Ptr_Of (Templates (Positive (Template)).Spec).all)
        .Module_Formals);

   function Has_Uninitialized (Template : Template_Index) return Boolean is
      Ignore : Lists.List;
   begin
      Found_Uninitialized := False;
      Ignore := Deep_Copy (Module.Tree (Tree_Ptr_Of
        (Templates (Positive (Template)).Its_Body).all).Class_Locals);
      return Found_Uninitialized;
   end Has_Uninitialized;

   function Is_Sample (Unit : Module.Tree) return Boolean is
     (Ada.Strings.Fixed.Tail (Subtree_Image (Unit.Name), 7) = "@Sample");

   function Is_Shared (Template : Template_Index) return Boolean is
     (Templates (Positive (Template)).Is_Shared);

   function Shared_Name (Info : Template_Info; Pos : Position)
     return Optional_Tree is
      Name : constant Optional_Tree :=
        Module.Tree (Tree_Ptr_Of (Info.Spec).all).Name;
      Simple : constant Optional_Tree :=
        Id (Strings.Simple_Name (Subtree_Image (Name)) & "@Shared", Pos);
   begin
      return
        (if Is_Null (Prefix (Name)) then Simple
         else Qualified_Name.Make
           (Prefix => Deep_Copy (Prefix (Name)), Id => Simple));
   end Shared_Name;

   function Wrapper_Name (I : Positive) return String is
   --  Return the name of the function or procedure of an instance that is
   --  passed to the shared unit for the Ith formal parameter
      Img : constant String := Positive'Image (I);
   begin
      return "@Actual_" & Img (Img'First + 1 .. Img'Last);
   end Wrapper_Name;

   function Value_Function
     (Name : Optional_Tree; Formal : Optional_Tree;
      Kind : Operation.Operation_Kind_Enum;
      Value : Optional_Tree := Null_Optional_Tree) return Optional_Tree is
   --  Return a function without parameters whose result has the type of the
   --  formal object Formal.  If Value is not null, then it is the result.
      Pos : constant Position := Find_Source_Pos (Formal);
   begin
      return Operation.Make
        (Name => Name,
         Operation_Kind => Kind,
         Operation_Inputs => Lists.Empty_List,
         Operation_Outputs => Lists.Make
           ((1 => Param_Decl.Make
              (Name => Null_Optional_Tree,
               Kind => Param_Decl.Default_Param,
               Locking => Param_Decl.Not_Locked,
               Is_Optional => False,
               Param_Type => Deep_Copy
                 (Param_Decl.Tree (Tree_Ptr_Of (Formal).all).Param_Type),
               Param_Default => Null_Optional_Tree))),
         Preconditions => Null_Optional_Tree,
         Postconditions => Null_Optional_Tree,
         Is_Def => Not_Null (Value),
         Is_Expression_Function => Not_Null (Value),
         Statements =>
           (if Is_Null (Value) then Null_Optional_Tree
            else Invocation.Make
              (Kind => Invocation.Class_Aggregate,
               Prefix => Null_Optional_Tree,
               Operands => Lists.Make ((1 => Value)),
               Source_Pos => Pos)));
   end Value_Function;

   function Make_Shared (Template : Template_Index; Is_Interface : Boolean)
     return Optional_Tree is
      Info : Template_Info renames Templates (Positive (Template));
      Spec : Module.Tree renames
        Module.Tree (Tree_Ptr_Of (Info.Spec).all);
      Pos : constant Position := Find_Source_Pos (Spec.Name);
      Formals, Values : Lists.List;
      Result : Optional_Tree;
   begin
      Info.Is_Shared := True;
      for I in 1 .. Lists.Length (Spec.Module_Formals) loop
         declare
            Formal :  Optional_Tree :=
              Deep_Copy (Lists.Nth_Element (Spec.Module_Formals, I));
            T : Tree'Class renames Tree_Ptr_Of (Formal).all;
         begin
            if T in Type_Decl.Tree then
               Type_Decl.Tree (T).Type_Definition := Invocation.Make
                 (Kind => Invocation.Module_Instantiation,
                  Prefix => Qualified_Name.Make
                    (Prefix => Qualified_Name.Make
                       (Prefix => Id ("A2X", Pos), Id => Id ("Core", Pos)),
                     Id => Id ("Comparable", Pos)),
                  Operands => Lists.Empty_List,
                  Source_Pos => Pos);
            elsif T in Param_Decl.Tree then
               --  Pass a function that returns the value, since the value
               --  might not be known until the instance is elaborated.
               --  A function with the name of the formal calls it.
               Lists.Append (Values, Value_Function
                 (Deep_Copy (Param_Decl.Tree (T).Name), Formal,
                  Operation.Function_Operation,
                  Value =>
                    (if Is_Interface then Null_Optional_Tree
                     else Invocation.Make
                       (Kind => Invocation.Operation_Call,
                        Prefix => Id (Wrapper_Name (I), Pos),
                        Operands => Lists.Empty_List,
                        Source_Pos => Pos))));
               Formal := Param_Decl.Make
                 (Name => Id (Wrapper_Name (I), Pos),
                  Kind => Param_Decl.Default_Param,
                  Locking => Param_Decl.Not_Locked,
                  Is_Optional => False,
                  Param_Type => Value_Function
                    (Null_Optional_Tree, Formal,
                     Operation.Func_Type_Specifier),
                  Param_Default => Null_Optional_Tree);
            elsif T in Operation.Tree then
               --  A parameter whose type is a subprogram type
               declare
                  Op : Operation.Tree renames Operation.Tree (T);
                  Name : constant Optional_Tree := Op.Name;
               begin
                  Op.Op_Equiv := Null_Optional_Tree;
                  Op.Name := Null_Optional_Tree;
                  Op.Operation_Kind :=
                    (if Lists.Is_Empty (Op.Operation_Outputs)
                     then Operation.Proc_Type_Specifier
                     else Operation.Func_Type_Specifier);
                  Formal := Param_Decl.Make
                    (Name => Name,
                     Kind => Param_Decl.Default_Param,
                     Locking => Param_Decl.Not_Locked,
                     Is_Optional => False,
                     Param_Type => Formal,
                     Param_Default => Null_Optional_Tree);
               end;
            end if;
            Lists.Append (Formals, Formal);
         end;
      end loop;
      Lists.Append (Values,
        (if Is_Interface then Deep_Copy (Spec.Module_Exports)
         else Deep_Copy
           (Module.Tree (Tree_Ptr_Of (Info.Its_Body).all).Class_Locals)));
      Result := Module.Make
        (Name => Shared_Name (Info, Pos),
         Add_On_Label => Lists.Empty_List,
         Is_Interface => Is_Interface,
         Is_Abstract => False,
         Is_Private => False,
         Is_Concurrent => False,
         Is_Limited => True,
         Has_Formals => True,
         Module_Formals => Formals,
         Extends_Interface => Null_Optional_Tree,
         Implements_Interfaces => Lists.Empty_List,
         Class_Locals =>
           (if Is_Interface then Lists.Empty_List else Values),
         Module_Exports =>
           (if Is_Interface then Values else Lists.Empty_List),
         Module_New_Exports => Lists.Empty_List,
         Module_Implements => Lists.Empty_List);
      Module.Tree (Tree_Ptr_Of (Result).all).Is_Shared := True;
      Module.Tree (Tree_Ptr_Of (Result).all).Import_Clauses := Module.Tree
        (Tree_Ptr_Of (if Is_Interface then Info.Spec else Info.Its_Body).all)
          .Import_Clauses;
      return Result;
   end Make_Shared;

   procedure Forward_Body
     (Template : Template_Index; Unit : in out Module.Tree;
      Parent : out Symbols.Region_Ptr) is
      Info : constant Template_Info := Templates (Positive (Template));
      Spec : Module.Tree renames
        Module.Tree (Tree_Ptr_Of (Info.Spec).all);
      Pos : constant Position := Find_Source_Pos (Spec.Name);

      function Shared_Instance return Optional_Tree is
         Actuals : Lists.List;
      begin
         for I in 1 .. Lists.Length (Spec.Module_Formals) loop
            declare
               Formal : constant Optional_Tree :=
                 Lists.Nth_Element (Spec.Module_Formals, I);
            begin
               Lists.Append (Actuals,
                 (if Tree_Ptr_Of (Formal).all in Type_Decl.Tree
                  then Deep_Copy (Name_Of_Formal (Formal))
                  else Id (Wrapper_Name (I), Pos)));
            end;
         end loop;
         return Invocation.Make
           (Kind => Invocation.Module_Instantiation,
            Prefix => Shared_Name (Info, Pos),
            Operands => Actuals,
            Source_Pos => Pos);
      end Shared_Instance;
   begin
      Parent := Info.Body_Region;
      --  The actual for a formal subprogram can be an operator, attribute or
      --  entry, so pass a subprogram that calls it.
      for I in 1 .. Lists.Length (Spec.Module_Formals) loop
         if Tree_Ptr_Of (Lists.Nth_Element (Spec.Module_Formals, I)).all in
           Operation.Tree
         then
            declare
               Decl : constant Optional_Tree :=
                 Deep_Copy (Lists.Nth_Element (Spec.Module_Formals, I));
               Op : Operation.Tree renames
                 Operation.Tree (Tree_Ptr_Of (Decl).all);
            begin
               Op.Op_Equiv := Deep_Copy (Op.Name);
               Op.Name := Id (Wrapper_Name (I), Pos);
               Op.Is_Def := True;
               Make_Body_Of_Renaming (Decl);
               Lists.Append (Unit.Class_Locals, Decl);
            end;
         elsif Tree_Ptr_Of (Lists.Nth_Element (Spec.Module_Formals, I)).all in
           Param_Decl.Tree
         then
            declare
               Formal : constant Optional_Tree :=
                 Lists.Nth_Element (Spec.Module_Formals, I);
            begin
               Lists.Append (Unit.Class_Locals, Value_Function
                 (Id (Wrapper_Name (I), Pos), Formal,
                  Operation.Function_Operation,
                  Value => Deep_Copy (Name_Of_Formal (Formal))));
            end;
         end if;
      end loop;
      for I in 1 .. Lists.Length (Spec.Module_Exports) loop
         declare
            Decl : constant Optional_Tree :=
              Deep_Copy (Lists.Nth_Element (Spec.Module_Exports, I));
            Op : Operation.Tree renames
              Operation.Tree (Tree_Ptr_Of (Decl).all);
         begin
            if not Op.Is_Def and then Is_Null (Op.Op_Equiv) then
               Op.Op_Equiv := Qualified_Name.Make
                 (Prefix => Shared_Instance, Id => Deep_Copy (Op.Name));
               Op.Is_Def := True;
               Make_Body_Of_Renaming (Decl);
               Lists.Append (Unit.Class_Locals, Decl);
            end if;
         end;
      end loop;
   end Forward_Body;

   function As_Block_Body (Unit : Module.Tree) return Optional_Tree is

      procedure Clear_Global (Items : Lists.List) is
      --  The variables are now local to a subprogram
      begin
         for I in 1 .. Lists.Length (Items) loop
            if Not_Null (Lists.Nth_Element (Items, I))
              and then Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all in
                Obj_Decl.Tree
            then
               Obj_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Items, I)).all).Is_Global :=
                   False;
            end if;
         end loop;
      end Clear_Global;

      Decls : Lists.List;
      Result : Optional_Tree;
   begin
      Clear_Global (Unit.Class_Locals);
      Clear_Global (Unit.Module_Exports);
      if Unit.Is_Interface then
         Clear_Global (Unit.Module_Implements);
      end if;
      Lists.Append (Decls, Unit.Class_Locals);
      Lists.Append (Decls, Unit.Module_Exports);
      if Unit.Is_Interface then
         Lists.Append (Decls, Unit.Module_Implements);
         Result := Sequence (Decls);
      else
         Result := Sequence (Decls);
         if not Lists.Is_Empty (Unit.Module_Implements) then
            Result := Binary.Make
              (Operator => Binary.Then_Stmt_Op,
               Left_Operand => Result,
               Right_Operand => Lists.Nth_Element (Unit.Module_Implements, 1),
               Source_Pos => Module.Find_Source_Pos (Unit));
         end if;
      end if;
      if Is_Null (Result) then
         return Null_Statement (Module.Find_Source_Pos (Unit));
      end if;
      return Result;
   end As_Block_Body;

   procedure Move_Statements (Unit : in out Module.Tree) is
      Pos : constant Position := Module.Find_Source_Pos (Unit);
      Prefix : constant String :=
        Strings.Simple_Name (Subtree_Image (Unit.Name)) & '@';

      function Boolean_Name (Name : String) return Optional_Tree is
        (Qualified_Name.Make
           (Prefix => Id ("Standard", Pos), Id => Id (Name, Pos)));
   begin
      if Lists.Is_Empty (Unit.Module_Implements)
        or else Is_Null (Lists.Nth_Element (Unit.Module_Implements, 1))
      then
         return;
      end if;
      Lists.Append (Unit.Class_Locals, Operation.Make
        (Name => Id (Prefix & "Elaborate", Pos),
         Operation_Kind => Operation.Function_Operation,
         Operation_Inputs => Lists.Empty_List,
         Operation_Outputs => Lists.Make ((1 => Param_Decl.Make
           (Name => Null_Optional_Tree,
            Kind => Param_Decl.Default_Param,
            Locking => Param_Decl.Not_Locked,
            Is_Optional => False,
            Param_Type => Boolean_Name ("Boolean"),
            Param_Default => Null_Optional_Tree))),
         Preconditions => Null_Optional_Tree,
         Postconditions => Null_Optional_Tree,
         Is_Def => True,
         Statements => Binary.Make
           (Operator => Binary.Next_Stmt_Op,
            Left_Operand => Block_Stmt.Make
              (Source_Pos => Pos,
               Block_Body => Lists.Nth_Element (Unit.Module_Implements, 1)),
            Right_Operand => Control_Stmt.Make
              (Kind => Control_Stmt.Return_Stmt,
               Applies_To => Control_Stmt.Operation_Body,
               Id => Null_Optional_Tree,
               Values => Id ("#True", Pos),
               Source_Pos => Pos))));
      Lists.Append (Unit.Class_Locals, Obj_Decl.Make
        (Name => Identifier.Tree
           (Tree_Ptr_Of (Id (Prefix & "Elaborated", Pos)).all),
         Is_Var => False,
         Is_Const => True,
         Is_Ref => False,
         Is_Optional => False,
         Obj_Type => Boolean_Name ("Boolean"),
         Obj_Value => Invocation.Make
           (Kind => Invocation.Operation_Call,
            Prefix => Id (Prefix & "Elaborate", Pos),
            Operands => Lists.Empty_List)));
      Unit.Module_Implements := Lists.Empty_List;
   end Move_Statements;

   package Name_Sets is new Ada.Containers.Indefinite_Ordered_Sets (String);

   function Plain_Name (Name : String) return String is
   --  Remove the marks at the front of a name
     (if Name'Length > 1 and then Name (Name'First) = '!'
      then Plain_Name (Name (Name'First + 1 .. Name'Last)) else Name);

   procedure Add_Names (OT : Optional_Tree; Names : in out Name_Sets.Set);
   --  Add the identifiers in OT to Names, except the ones in the body of a
   --  subprogram

   procedure Add_Names (OT : Optional_Tree; Names : in out Name_Sets.Set) is
      procedure Add_List (List : Lists.List) is
      begin
         for I in 1 .. Lists.Length (List) loop
            Add_Names (Lists.Nth_Element (List, I), Names);
         end loop;
      end Add_List;
   begin
      if Is_Null (OT) then
         return;
      end if;
      declare
         T : Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Identifier.Tree then
            Names.Include (Plain_Name (Id_Str (OT)));
         elsif T in Operation.Tree then
            Add_List (Operation.Tree (T).Operation_Inputs);
            Add_List (Operation.Tree (T).Operation_Outputs);
            Add_Names (Operation.Tree (T).Op_Equiv, Names);
         elsif T in Module.Tree then
            Add_Names (Module.Tree (T).Instance_Of, Names);
            Add_Names (Module.Tree (T).Extends_Interface, Names);
            Add_List (Module.Tree (T).Implements_Interfaces);
            Add_List (Module.Tree (T).Class_Locals);
            Add_List (Module.Tree (T).Module_Exports);
         elsif T in Type_Decl.Tree then
            Add_Names (Type_Decl.Tree (T).Type_Definition, Names);
         elsif T in Block_Stmt.Tree then
            Add_Names (Block_Stmt.Tree (T).Block_Body, Names);
         elsif T in Obj_Decl.Tree then
            Add_Names (Obj_Decl.Tree (T).Obj_Type, Names);
            Add_Names (Obj_Decl.Tree (T).Obj_Value, Names);
         elsif T in Param_Decl.Tree then
            Add_Names (Param_Decl.Tree (T).Param_Type, Names);
            Add_Names (Param_Decl.Tree (T).Param_Default, Names);
         elsif T in Qualified_Name.Tree then
            Add_Names (Qualified_Name.Tree (T).Prefix, Names);
            if Id_Str (Qualified_Name.Tree (T).Id) in
              "Access_Values" | "Access_Constant_Values"
            then
               --  See Put_Types_First
               Names.Include (Id_Str (Qualified_Name.Tree (T).Id));
            end if;
         elsif T in Selection.Tree then
            Add_Names (Selection.Tree (T).Prefix, Names);
         elsif T in Reference.Tree
           and then Id_Str (Reference.Tree (T).Key) /= ""
         then
            --  The key is almost always the name of a component or parameter
            Add_Names (Reference.Tree (T).Referent, Names);
         else
            for I in 1 .. Num_Operands (T) loop
               Add_Names (Nth_Operand (T, I), Names);
            end loop;
         end if;
      end;
   end Add_Names;

   procedure Add_Default_Names
     (OT : Optional_Tree; Names : in out Name_Sets.Set;
      In_Default : Boolean := False) is
   --  If OT is a package, then add the names of the types whose default values
   --  are used for the components of the types declared in it, which are in
   --  the functions T@Init.  In_Default is True within such a function.
      procedure Add_List (List : Lists.List) is
      begin
         for I in 1 .. Lists.Length (List) loop
            Add_Default_Names
              (Lists.Nth_Element (List, I), Names, In_Default);
         end loop;
      end Add_List;
   begin
      if Is_Null (OT) then
         return;
      end if;
      declare
         T : Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if In_Default then
            if T in Identifier.Tree then
               Names.Include (Plain_Name (Id_Str (OT)));
            elsif T in Reference.Tree then
               Add_Default_Names (Reference.Tree (T).Referent, Names, True);
            elsif T in Selection.Tree then
               --  The enclosing package can be the prefix
               Add_Default_Names (Selection.Tree (T).Prefix, Names, True);
               Add_Default_Names (Selection.Tree (T).Selector, Names, True);
            else
               for I in 1 .. Num_Operands (T) loop
                  Add_Default_Names (Nth_Operand (T, I), Names, True);
               end loop;
            end if;
         elsif T in Module.Tree and then not Module.Tree (T).Treat_As_Type then
            Add_List (Module.Tree (T).Module_Exports);
            Add_List (Module.Tree (T).Module_Implements);
         elsif T in Operation.Tree
           and then Ada.Strings.Fixed.Tail
             (Id_Str (Operation.Tree (T).Name), 5) = "@Init"
         then
            Add_Default_Names (Operation.Tree (T).Statements, Names, True);
         elsif T in Implements_Element.Tree then
            Add_List (Implements_Element.Tree (T).Elements);
         end if;
      end;
   end Add_Default_Names;

   procedure Put_Types_First (Decls : in out Lists.List) is
      Num : constant Natural := Lists.Length (Decls);
      Used : array (1 .. Num) of Name_Sets.Set;
      Used_Defaults : array (1 .. Num) of Name_Sets.Set;
      --  See Add_Default_Names
      Is_Done : array (1 .. Num) of Boolean := (others => False);
      Result : Lists.List;

      function Decl (I : Positive) return Optional_Tree is
        (Lists.Nth_Element (Decls, I));

      function Is_Type_Or_Object (I : Positive) return Boolean is
        (Tree_Ptr_Of (Decl (I)).all in Type_Decl.Tree | Obj_Decl.Tree
         or else
           (Tree_Ptr_Of (Decl (I)).all in Module.Tree
            and then Module.Tree (Tree_Ptr_Of (Decl (I)).all)
              .Treat_As_Type));

      function Name (I : Positive) return String is
         T : Tree'Class renames Tree_Ptr_Of (Decl (I)).all;
      begin
         return Id_Str
           (if T in Type_Decl.Tree then Type_Decl.Tree (T).Name
            elsif T in Module.Tree then Module.Tree (T).Name
            elsif T in Operation.Tree then Operation.Tree (T).Name
            elsif T in Obj_Decl.Tree
            then Identifier.Make
              (Obj_Decl.Tree (T).Name.Str, Obj_Decl.Tree (T).Name.Source_Pos)
            else Null_Optional_Tree);
      end Name;

      function Has_Suffix (Str, Suffix : String) return Boolean is
        (Ada.Strings.Fixed.Tail (Str, Suffix'Length) = Suffix);

      function Uses_Default_Of (I, J : Positive) return Boolean is
      --  Return True if J is the function T@Init of a type T that is used by
      --  I, which is such a function of another type, or if I is a hidden
      --  function of T that calls J, or if I is a package with such a function
      --  that uses T
        ((Has_Suffix (Name (J), "@Init")
          and then
            (Has_Suffix (Name (I), "@Init")
             or else Has_Suffix (Name (I), "@Extend"))
          and then Used (I).Contains
            (Name (J) (Name (J)'First .. Name (J)'Last - 5))
          and then Ada.Strings.Fixed.Index
            (Name (I), Name (J) (Name (J)'First .. Name (J)'Last - 4)) /= 1)
        or else
          --  The T@Init of an extension calls its T@Extend
          (Has_Suffix (Name (I), "@Init")
           and then Name (J) =
             Name (I) (Name (I)'First .. Name (I)'Last - 4) & "Extend")
        or else
          --  T@Init_From calls T@Init
          (Has_Suffix (Name (J), "@Init")
           and then Name (I) = Name (J) & "_From")
        or else
          (Has_Suffix (Name (J), "@Init")
           and then Used_Defaults (I).Contains
             (Name (J) (Name (J)'First .. Name (J)'Last - 5))));

      function Is_Blocked (I : Positive) return Boolean is
      --  Return True if I uses a type that is still to come, or something
      --  before it that is waiting for such a type
        (for some J in 1 .. Num =>
           J /= I and then not Is_Done (J)
             and then
               (((J < I or else Is_Type_Or_Object (J))
                 and then Name (J) /= "" and then Name (J) /= Name (I)
                 and then Used (I).Contains (Name (J)))
                or else Uses_Default_Of (I, J)));

      Found : Boolean;
   begin
      for I in 1 .. Num loop
         if Is_Null (Decl (I)) then
            return;
         end if;
         Add_Names (Decl (I), Used (I));
         Add_Default_Names (Decl (I), Used_Defaults (I));
         if Tree_Ptr_Of (Decl (I)).all in Operation.Tree
           and then
             (Has_Suffix (Name (I), "@Init")
              or else Ada.Strings.Fixed.Index (Name (I), "@Requeue@") /= 0)
           --  The operation to requeue on an entry names the body of the
           --  entry, which can wait for the type of a parameter
         then
            Add_Names
              (Operation.Tree (Tree_Ptr_Of (Decl (I)).all).Statements,
               Used (I));
         end if;
         if Tree_Ptr_Of (Decl (I)).all in Type_Decl.Tree
           and then
             (Used (I).Contains ("Access_Values")
              or else Used (I).Contains ("Access_Constant_Values"))
         then
            --  An access type can precede what it designates
            Used (I).Clear;
         end if;
      end loop;
      loop
         Found := False;
         for I in 1 .. Num loop
            if not Is_Done (I) and then not Is_Blocked (I) then
               Lists.Append (Result, Decl (I));
               Is_Done (I) := True;
               Found := True;
               exit when (for some J in 1 .. I - 1 => not Is_Done (J));
            end if;
         end loop;
         exit when not Found;
      end loop;
      for I in 1 .. Num loop
         if not Is_Done (I) then
            --  There is a cycle
            Lists.Append (Result, Decl (I));
         end if;
      end loop;
      Decls := Result;
   end Put_Types_First;

   function Sequence (Items : Lists.List) return Optional_Tree is
      Result : Optional_Tree := Null_Optional_Tree;
   begin
      for I in 1 .. Lists.Length (Items) loop
         declare
            Item : Optional_Tree := Lists.Nth_Element (Items, I);
         begin
            if Not_Null (Item)
              and then Tree_Ptr_Of (Item).all in Module.Tree
              and then not Module.Tree (Tree_Ptr_Of (Item).all).Treat_As_Type
            then
               Item := Block_Stmt.Make
                 (Source_Pos => Find_Source_Pos (Item),
                  Block_Body => Null_Statement (Find_Source_Pos (Item)));
               Block_Stmt.Tree (Tree_Ptr_Of (Item).all).Package_Tree :=
                 Lists.Nth_Element (Items, I);
            end if;
            Result :=
              (if I = 1 then Item
               else Binary.Make
                 (Operator => Binary.Next_Stmt_Op,
                  Left_Operand => Result,
                  Right_Operand => Item));
         end;
      end loop;
      return Result;
   end Sequence;

end PSC.Trees.Semantics.Instances;
