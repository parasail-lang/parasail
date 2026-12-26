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

with Ada.Characters.Handling;
with PSC.Strings;

with PSC.Trees.Assign_Stmt;
with PSC.Trees.Block_Stmt;
with PSC.Trees.While_Stmt;
with PSC.Trees.For_Loop_Construct;
with PSC.Trees.Iterator;
with PSC.Trees.Module;
with PSC.Trees.Semantics.Instances;
with PSC.Trees.Binary;
with PSC.Trees.Conditional;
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
                in Reference.Tree);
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

      function Select_From (Prefix, Selector : Optional_Tree)
        return Sym_Ptr is
      begin
         if Tree_Ptr_Of (Selector).all not in Identifier.Tree then
            return null;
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
            Result := Lookup_In_Region_Chain (From, Identifier.Tree (T).Str);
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

   function Type_Symbol (Name : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
      Result : constant Sym_Ptr :=
        (if Is_Null (Name) then null
         else Name_Symbol (Qualifier.Unqualified_Tree (Name), From));
   begin
      return
        (if Result /= null and then Result.Kind = Type_Sym_Kind then Result
         else null);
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
            Result : constant Sym_Ptr := Type_Symbol
              (Type_Decl.Tree
                 (Tree_Ptr_Of (Sym.Definition).all).Type_Definition,
               Sym.Enclosing_Region);
         begin
            return (if Result = Sym then null else Result);
         end;
      end if;
      return null;
   end Parent;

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
            Std : constant Optional_Tree :=
              Standard_Bound (Sym, Attribute, Pos);
         begin
            if Not_Null (Std) then
               return Std;
            end if;
         end;
         Result := Find (Sym, Attribute);
      else
         Result := Find (Sym, Dim_Suffix (Attribute, Dimension));
         if Result = null and then Dimension > 1 then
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
      function Is_Function (Name : Optional_Tree) return Boolean is
         Sym : constant Sym_Ptr := Name_Symbol (Name, From);
      begin
         return Sym /= null and then Sym.Kind = Operation_Sym_Kind
           and then Tree_Ptr_Of (Sym.Definition).all in Operation.Tree
           --  Exclude the literals of enumerations
           and then not
             (Not_Null (Operation.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Statements)
              and then Tree_Ptr_Of (Operation.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Statements).all in
                  Invocation.Tree
              and then Invocation."="
                (Invocation.Tree (Tree_Ptr_Of (Operation.Tree
                   (Tree_Ptr_Of (Sym.Definition).all).Statements).all).Kind,
                 Invocation.Class_Aggregate));
      end Is_Function;
   begin
      if Is_Null (OT) then
         return True;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Identifier.Tree | Selection.Tree then
            return not Is_Function (OT);
         elsif T in Reference.Tree then
            return Is_Evaluated_Once (Reference.Tree (T).Referent, From);
         elsif T in Qualifier.Tree then
            return Is_Evaluated_Once (Qualifier.Tree (T).Operand, From);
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
            return True;
         end if;
      end;
   end Is_Evaluated_Once;

   function Fill
     (Sym : Sym_Ptr; Arr, First, Last, Value : Optional_Tree;
      From : Region_Ptr; Pos : Position) return Optional_Tree is
   --  Return a call that returns Arr with components First .. Last replaced
   --  by Value, evaluated for each of them.  Sym is the array type.
     (Call
        (Member (Sym, """fill_range""", From, Pos),
         Lists.Make
           ((Arr, First, Last,
             Operation.Make
               (Name => Null_Optional_Tree,
                Operation_Kind => Operation.Lambda_Operation,
                Operation_Inputs => Lists.Make
                  ((1 => Param_Decl.Make
                      (Name => Id ("@Index", Pos),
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

   function Default_Value
     (Sym : Sym_Ptr; From : Region_Ptr; Pos : Position;
      Bounds_Sym : Sym_Ptr := null; Dimension : Positive := 1;
      Constraint : Lists.List := Lists.Empty_List) return Optional_Tree is
      Bounds_From : constant Sym_Ptr :=
        (if Bounds_Sym = null then Sym else Bounds_Sym);
      Init : Sym_Ptr;

      function Index_Bound (Attribute : String) return Optional_Tree is
         Index : Optional_Tree;
      begin
         if Lists.Length (Constraint) < Dimension then
            return Bound (Bounds_From, Attribute, Dimension, From, Pos);
         end if;
         Index := Lists.Nth_Element (Constraint, Dimension);
         if not Is_Interval (Index) then
            return Bound
              (Type_Symbol (Index, From), Attribute, 0, From, Pos);
         elsif Attribute = "First" then
            return Copy_Tree
              (Binary.Tree (Tree_Ptr_Of (Index).all).Left_Operand);
         else
            return Copy_Tree
              (Binary.Tree (Tree_Ptr_Of (Index).all).Right_Operand);
         end if;
      end Index_Bound;
   begin
      if Sym = null then
         return Null_Optional_Tree;
      elsif Is_Array (Sym) then
         declare
            Low : Optional_Tree := Index_Bound ("First");
            High : Optional_Tree := Index_Bound ("Last");
            Comp : constant Sym_Ptr := Find (Sym, "Comp");
            Row : constant Sym_Ptr := Find (Sym, "Row");
            Comp_Sym : constant Sym_Ptr := Comp;
            Comp_Value : Optional_Tree;
         begin
            if Is_Null (Low) then
               Low := Bound (Sym, "First", 1, From, Pos);
               High := Bound (Sym, "Last", 1, From, Pos);
            end if;
            if Is_Null (Low) then
               return Null_Optional_Tree;
            end if;
            Comp_Value :=
              (if Row /= null
               then Default_Value
                 (Row, From, Pos, Bounds_From, Dimension + 1, Constraint)
               else Default_Value (Comp_Sym, From, Pos));
            if Is_Null (Comp_Value) then
               Comp_Value := Id ("null", Pos);
            else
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

   function Array_Aggregate
     (Sym : Sym_Ptr; Operands : Lists.List;
      From : Region_Ptr; Pos : Position;
      Bounds_Sym : Sym_Ptr := null; Dimension : Positive := 1)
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
           Bound (Bounds_From, "First", Dimension, From, Pos);
      begin
         if Is_Null (Low) then
            Low := Bound (Sym, "First", 1, From, Pos);
         end if;
         return Low;
      end Low_Bound;

      function High_Bound return Optional_Tree is
         High : Optional_Tree :=
           Bound (Bounds_From, "Last", Dimension, From, Pos);
      begin
         if Is_Null (High) then
            High := Bound (Sym, "Last", 1, From, Pos);
         end if;
         return High;
      end High_Bound;

      function Value (OT : Optional_Tree) return Optional_Tree is
      --  Return the value for a component
         Result : Optional_Tree := OT;
         Comp_Type : constant Sym_Ptr := (if Row /= null then Row else Comp);
      begin
         if Is_Box (OT) then
            Result :=
              (if Row /= null
               then Default_Value (Row, From, Pos, Bounds_From, Dimension + 1)
               else Default_Value (Comp, From, Pos));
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
               From, Pos,
               Bounds_Sym => (if Row /= null then Bounds_From else null),
               Dimension => (if Row /= null then Dimension + 1 else 1));
            if Is_Null (Result) then
               Has_Bounds := False;
            end if;
         elsif Row = null then
            Result := Checked (Result, Comp, From);
         end if;
         return Result;
      end Value;

      function Is_Others (OT : Optional_Tree) return Boolean is
        (Tree_Ptr_Of (OT).all in Reference.Tree
         and then Is_Box (Reference.Tree (Tree_Ptr_Of (OT).all).Key));

      procedure Put_Range (Low, High, Comp_Value : Optional_Tree) is
         Is_Fixed : constant Boolean := Is_Evaluated_Once (Comp_Value, From);
      begin
         if Is_Fixed then
            Result := Call
              (Member (Sym, """put_range""", From, Pos),
               Lists.Make ((Result, Low, High, Comp_Value)), Pos);
         else
            Result := Fill (Sym, Result, Low, High, Comp_Value, From, Pos);
         end if;
      end Put_Range;

      procedure Add_Choice (Choice, Comp_Value : Optional_Tree) is
      --  Add the components for a choice to Result
         Choice_Sym : Sym_Ptr;
      begin
         if Tree_Ptr_Of (Choice).all in Binary.Tree
           and then Binary.Tree (Tree_Ptr_Of (Choice).all).Operator =
             Binary.Combine_Op
         then
            Add_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand,
               Comp_Value);
            Add_Choice
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand,
               Comp_Value);
         elsif Is_Interval (Choice) then
            Put_Range
              (Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand,
               Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand,
               Comp_Value);
         else
            Choice_Sym := Type_Symbol (Choice, From);
            if Choice_Sym /= null then
               Put_Range
                 (Bound_Or_Base (Choice_Sym, "First", From, Pos),
                  Bound_Or_Base (Choice_Sym, "Last", From, Pos),
                  Comp_Value);
            else
               Result := Call
                 (Member (Sym, "Put_One", From, Pos),
                  Lists.Make ((Result, Choice, Comp_Value)), Pos);
            end if;
         end if;
      end Add_Choice;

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
               elsif Tree_Ptr_Of (Opnd).all in Reference.Tree then
                  Add (Copy_Tree
                    (Reference.Tree (Tree_Ptr_Of (Opnd).all).Key));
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

   begin  --  Array_Aggregate
      Result :=
        Call (Member (Sym, """[]""", From, Pos), Lists.Empty_List, Pos);

      --  "others" fills the whole array first
      for I in 1 .. Lists.Length (Operands) loop
         if Is_Others (Lists.Nth_Element (Operands, I)) then
            if Is_Null (Low_Bound) or else Is_Null (High_Bound) then
               return Null_Optional_Tree;
            end if;
            declare
               Filler : constant Optional_Tree := Value
                 (Reference.Tree
                    (Tree_Ptr_Of (Lists.Nth_Element (Operands, I)).all)
                      .Referent);
            begin
               Result :=
                 (if Is_Evaluated_Once (Filler, From)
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

   function Is_Record (Sym : Sym_Ptr) return Boolean is
   --  Return True if Sym is a record or private type, or a subtype of one.
   --  Such a type has a module of the same name.
      Next : Sym_Ptr := Sym;
      Module : Sym_Ptr;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
         Module := Lookup_In_Region (Next.Enclosing_Region, Next.Str);
         while Module /= null loop
            if Module.Kind = Module_Sym_Kind
              and then Module.Nested_Region /= null
              and then Is_Strict_Ada_Region (Module.Nested_Region)
            then
               return True;
            end if;
            Module := Next_Homonym_In_Region (Module);
         end loop;
         Next := Parent (Next);
      end loop;
      return False;
   end Is_Record;

   function Membership
     (Value, Choices : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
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
      elsif Is_Class_Wide (Choices) then
         return Tag_Test
           (Qualifier.Qualify
              ((Qualifier.Is_Polymorphic => True, others => False),
               Property.Tree (Tree_Ptr_Of (Choices).all).Operand));
      else
         Sym := Type_Symbol (Choices, From);
         if Sym = null then
            return Binary.Make
              (Binary.Equal_Op, Value, Choices, Source_Pos => Pos);
         end if;
         Low := Bound (Sym, "First", 0, From, Pos);
         High := Bound (Sym, "Last", 0, From, Pos);
         if Is_Null (Low) and then Is_Null (High) then
            if Is_Record (Sym) then
               return Tag_Test (Choices);
            end if;
            --  TBD: Check array bounds and discriminants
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
         else
            return null;
         end if;
      end;
   end Symbol_Type;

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
               if Result /= null then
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
            return Type_Symbol
              (Module.Tree
                 (Tree_Ptr_Of (Unit.Definition).all).Extends_Interface,
               Sym.Enclosing_Region);
         end if;
         Unit := Next_Homonym_In_Region (Unit);
      end loop;
      return null;
   end Record_Parent;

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
         if Not_Null (Def)
           and then Tree_Ptr_Of (Def).all in Qualified_Name.Tree
           and then Tree_Ptr_Of (Qualified_Name.Tree
             (Tree_Ptr_Of (Def).all).Prefix).all in Invocation.Tree
         then
            Def := Qualified_Name.Tree (Tree_Ptr_Of (Def).all).Prefix;
            return
              (if Lists.Length (Invocation.Tree
                    (Tree_Ptr_Of (Def).all).Operands) /= 1
               then null
               else Type_Symbol
                 (Lists.Nth_Element (Invocation.Tree
                    (Tree_Ptr_Of (Def).all).Operands, 1),
                  Next.Enclosing_Region));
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

   function Extended_Type (Name : Optional_Tree; From : Region_Ptr)
     return Sym_Ptr is
   --  Like Subtype_Of, but handle function calls and user-defined indexing.
   --  Overloaded functions are assumed to have similar results, so this is
   --  only good for finding the aspects of the type.
      Result : Sym_Ptr;

      function Dereferenced (Sym : Sym_Ptr) return Sym_Ptr is
      --  If Sym is a reference type, then return the type of the element
         Discr : constant String := Aspect_Name (Sym, "Implicit_Dereference");
      begin
         return
           (if Discr = "" then Sym
            else Designated_Type (Symbol_Type (Component
              (Sym, Id (Discr, Source_Positions.Null_Source_Position)))));
      end Dereferenced;
   begin
      if Is_Null (Name) then
         return null;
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
         elsif T in Selection.Tree then
            Result := Extended_Type (Selection.Tree (T).Prefix, From);
            if Result = null then
               return Result_Type (Name_Symbol (Name, From));
            elsif Component (Result, Selection.Tree (T).Selector) /= null
            then
               return Symbol_Type
                 (Component (Result, Selection.Tree (T).Selector));
            elsif Tree_Ptr_Of (Selection.Tree (T).Selector).all in
              Identifier.Tree
            then
               return Result_Type (Operation_Of
                 (Result, Strings.To_String (Identifier.Tree (Tree_Ptr_Of
                    (Selection.Tree (T).Selector).all).Str)));
            end if;
         elsif T in Invocation.Tree
           and then Not_Null (Invocation.Tree (T).Prefix)
         then
            declare
               Prefix : constant Optional_Tree := Invocation.Tree (T).Prefix;
               Func : Sym_Ptr := Name_Symbol (Prefix, From);
            begin
               if Tree_Ptr_Of (Prefix).all in Identifier.Tree
                 and then Strings.To_String (Identifier.Tree
                   (Tree_Ptr_Of (Prefix).all).Str) = """deref"""
               then
                  return Designated_Type (Extended_Type
                    (Lists.Nth_Element (Invocation.Tree (T).Operands, 1),
                     From));
               elsif Func /= null and then Func.Kind = Type_Sym_Kind then
                  return Func;  --  A type conversion
               elsif Func /= null and then Func.Kind = Operation_Sym_Kind then
                  return Dereferenced (Result_Type (Func));
               end if;
               Result := Extended_Type (Prefix, From);
               if Result = null then
                  return null;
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

   function Is_Variable (Name : Optional_Tree; From : Region_Ptr)
     return Boolean is
   --  Return True if Name, which denotes an object, can be updated
      T : Trees.Tree'Class renames Tree_Ptr_Of (Name).all;
      Sym : Sym_Ptr;
   begin
      if T in Identifier.Tree then
         Sym := Lookup_In_Region_Chain (From, Identifier.Tree (T).Str);
      elsif T in Selection.Tree then
         if Extended_Type (Selection.Tree (T).Prefix, From) /= null then
            return Is_Variable (Selection.Tree (T).Prefix, From);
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
               return True;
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
                (Iterator.Tree (Def).Kind, Iterator.Each_Value);
         end if;
      end;
   end Is_Variable;

   function Indexed_Container
     (Name : Optional_Tree; Operands : Lists.List;
      From : Region_Ptr; Want_Variable : Boolean; Pos : Position)
      return Optional_Tree is
      Prefix_Sym : constant Sym_Ptr := Name_Symbol (Name, From);
      Sym : Sym_Ptr;
      Result : Optional_Tree;
   begin
      if Prefix_Sym /= null
        and then Prefix_Sym.Kind in Operation_Sym_Kind | Type_Sym_Kind
          | Module_Sym_Kind
      then
         return Null_Optional_Tree;
      end if;
      Sym := Extended_Type (Name, From);
      if Sym = null then
         return Null_Optional_Tree;
      end if;
      if Tree_Ptr_Of (Name).all in Selection.Tree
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
                or else (Want_Variable and then Is_Variable (Name, From)))
            then For_Variable else For_Constant);
         Element : Sym_Ptr;
      begin
         if Func = "" then
            return Null_Optional_Tree;
         end if;
         Result := Call
           (Selection.Make (Prefix => Name, Selector => Id (Func, Pos)),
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

   function Is_Inherited_Operation
     (Name : Optional_Tree; From : Region_Ptr) return Boolean is
      Pkg, Next : Sym_Ptr;
      Str : Strings.U_String;
   begin
      if Tree_Ptr_Of (Name).all not in Selection.Tree
        or else not Is_Expanded_Name (Name)
      then
         return False;
      end if;
      declare
         T : Selection.Tree renames Selection.Tree (Tree_Ptr_Of (Name).all);
      begin
         Pkg := Name_Symbol (T.Prefix, From);
         Str := Identifier.Tree (Tree_Ptr_Of (T.Selector).all).Str;
      end;
      if Pkg = null or else Pkg.Kind /= Module_Sym_Kind
        or else Pkg.Nested_Region = null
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
                 and then Sem.Associated_Module.Parent_Module /= null
                 and then Inherits_Operation (Sem.Associated_Module, Str)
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
     (Name, Selector : Optional_Tree; From : Region_Ptr)
      return Optional_Tree is
      Pos : constant Position := Find_Source_Pos (Name);
      Prefix : Optional_Tree;
      Func, Result : Sym_Ptr;
   begin
      if Is_Null (Name) or else Tree_Ptr_Of (Name).all not in Invocation.Tree
        or else Is_Null (Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix)
      then
         return Null_Optional_Tree;
      end if;
      Prefix := Invocation.Tree (Tree_Ptr_Of (Name).all).Prefix;
      Func := Name_Symbol (Prefix, From);
      if Func = null and then Tree_Ptr_Of (Prefix).all in Selection.Tree
        and then Tree_Ptr_Of (Selection.Tree
          (Tree_Ptr_Of (Prefix).all).Selector).all in Identifier.Tree
      then
         --  Object.Operation (...)
         Func := Operation_Of
           (Extended_Type
              (Selection.Tree (Tree_Ptr_Of (Prefix).all).Prefix, From),
            Strings.To_String (Identifier.Tree (Tree_Ptr_Of (Selection.Tree
              (Tree_Ptr_Of (Prefix).all).Selector).all).Str));
      end if;
      if Func = null or else Func.Kind /= Operation_Sym_Kind then
         return Null_Optional_Tree;
      end if;
      Result := Result_Type (Func);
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

   procedure Expand_Loop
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
         Is_Of : constant Boolean := Iter.Kind = Iterator.Each_Value;
         Is_Reverse : constant Boolean :=
           Strings."=" (Iter.Direction, For_Loop_Construct.Reverse_Str);
         Container, Iterate_Type, Has_Element, Cursor : Sym_Ptr;
         Iterate, Element, Loop_Param, Update : Optional_Tree;

         function It return Optional_Tree is (Id ("@Iterator", Pos));
         function Cur return Optional_Tree is (Id ("@Cursor", Pos));
         function Of_It (Op : String) return Optional_Tree is
           (Selection.Make (Prefix => It, Selector => Id (Op, Pos)));
      begin
         if Is_Null (Iter.Obj_Value)
           or else (not Is_Of
             and then (Not_Null (Iter.Obj_Type)
               or else Is_Interval (Iter.Obj_Value)
               or else Type_Symbol (Iter.Obj_Value, From) /= null))
         then
            return;
         end if;
         Container := Extended_Type (Iter.Obj_Value, From);
         if Container = null or else Is_Array (Container) then
            return;
         end if;

         if Is_Of then
            if Aspect_Name (Container, "Default_Iterator") = "" then
               return;
            end if;
            Iterate_Type := Result_Type (Operation_Of
              (Container, Aspect_Name (Container, "Default_Iterator")));
            Iterate := Selection.Make
              (Prefix => Copy_Tree (Iter.Obj_Value),
               Selector => Id
                 (Aspect_Name (Container, "Default_Iterator"), Pos));
         else
            Iterate_Type := Container;
            Iterate := Iter.Obj_Value;
         end if;

         --  The iterator type comes from an instance of
         --  Ada.Iterator_Interfaces, perhaps by derivation
         for I in 1 .. Max_Chain loop
            Iterate_Type := Declared_Type (Iterate_Type);
            if Iterate_Type = null or else Iterate_Type.Enclosing_Region = null
            then
               return;
            end if;
            Has_Element := Lookup_In_Region
              (Iterate_Type.Enclosing_Region,
               Strings.String_Lookup ("Has_Element"));
            Cursor := Lookup_In_Region
              (Iterate_Type.Enclosing_Region,
               Strings.String_Lookup ("Cursor"));
            exit when Has_Element /= null and then Cursor /= null
              and then Sym_Name (Iterate_Type) in
                "Forward_Iterator" | "Reversible_Iterator";
            Iterate_Type := Record_Parent (Iterate_Type);
         end loop;
         if Has_Element = null or else Cursor = null then
            return;
         end if;

         if Is_Of then
            Element := Indexed_Container
              (Copy_Tree (Iter.Obj_Value), Lists.Make ((1 => Cur)), From,
               Want_Variable => True, Pos => Pos);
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
               Lists.Make ((1 => Cur)), Pos));
         T.Loop_Body := Block
           (Lists.Make
              ((Declare_Object
                  (It, Qualifier.Qualify
                     ((Qualifier.Is_Polymorphic => True, others => False),
                      Reference_To (Iterate_Type, From, Pos)), Iterate,
                   Is_Const => True),
                Declare_Object
                  (Cur, Reference_To (Cursor, From, Pos),
                   Of_It (if Is_Reverse then "Last" else "First")))),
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
         T.Iterators := Lists.Make ((1 => Iterator.Make
           (Kind => Iterator.Set_Iterator,
            Name => Id ("@Once", Pos),
            Is_Ref => False,
            Obj_Type => Selection.Make
              (Prefix => Id ("Standard", Pos), Selector => Id ("Integer", Pos)),
            Obj_Value => Interval (Id ("1", Pos), Id ("1", Pos), Pos))));
      end;
   end Expand_Loop;

   function Has_Numeric_Range (Sym : Sym_Ptr) return Boolean is
   --  Return True if Sym comes from a declaration like "type T is range L ..
   --  H".  Its bounds are parameters of a module rather than constants.
      Next : Sym_Ptr := Sym;
   begin
      for I in 1 .. Max_Chain loop
         exit when Next = null or else Next.Enclosing_Region = null;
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
         elsif Crosses_New_Type (Sym, Attribute) then
            --  The constant is of the parent type
            return Call
              (Reference_To (Sym, From, Pos), Lists.Make ((1 => Result)),
               Pos);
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
                 and then (for all C of Str => C in '0' .. '9')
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
                     if Comp.Kind = Object_Sym_Kind then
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
                          Checked (Ref.Referent, Symbol_Type (Comp), From);
                     end if;
                  end if;
               end;
               Lists.Append (Operands, Opnd);
            else
               Comp := Nth_Component (Sym, I);
               Lists.Append
                 (Operands,
                  (if Comp = null then Opnd
                   else Checked (Opnd, Symbol_Type (Comp), From)));
            end if;
         end;
      end loop;
      Agg.Operands := Operands;
   end Check_Components;

   function Unresolved_Copy (OT : Optional_Tree) return Optional_Tree is
   --  Return a copy of the expression OT that can be visited again.
   --  Copy_Tree by itself would copy the results of the first visit.
      Result : constant Optional_Tree := Copy_Tree (OT);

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
              | Qualified_Name.Tree | Reference.Tree
            then
               T.Sem_Info := null;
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

   function Checked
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

      function Is_Default return Boolean is
      --  Return True if Value is T'@Default, which is not initialized
        (Tree_Ptr_Of (Value).all in Property.Tree
         and then Strings.To_String
           (Identifier.Tree
              (Tree_Ptr_Of
                 (Property.Tree
                    (Tree_Ptr_Of (Value).all).Property_Id).all).Str) =
             "@Default");
   begin
      if Is_Null (Value) or else Sym = null or else Is_Array (Sym)
        or else Is_Check or else Is_Default
        or else Always_In_Range (Value, Sym)
      then
         return Value;
      end if;
      if Is_Aggregate (Value) then
         declare
            --  If Value has been visited, checks added to it would never be
            --  visited, so add them to a copy
            Result : constant Optional_Tree := Unresolved_Copy (Value);
         begin
            Check_Components
              (Invocation.Tree (Tree_Ptr_Of (Result).all), Sym, From);
            return Result;
         end;
      end if;
      Pos := Find_Source_Pos (Value);
      Get_Bounds (Sym, From, Pos, Low, High);
      if Is_Null (Low) or else Subtype_Of (Value, From) = Sym then
         --  No constraint, or a variable of the same subtype
         return Value;
      end if;
      return Call
        (Member (Sym, """check_range""", From, Pos),
         Lists.Make ((Value, Low, High)), Pos);
   end Checked;

   function Param_Check
     (Name : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
      Sym : constant Sym_Ptr := Subtype_Of (Name, From);
      Low, High : Optional_Tree;
   begin
      if Sym /= null and then Is_Array (Sym) then
         Low := Bound (Sym, "First", 1, From, Pos);
         High := Bound (Sym, "Last", 1, From, Pos);
         if Not_Null (Low) and then Not_Null (High) then
            return Call
              (Member (Sym, """check_length""", From, Pos),
               Lists.Make ((Name, Low, High)), Pos);
         end if;
      elsif Sym /= null then
         Get_Bounds (Sym, From, Pos, Low, High);
         if Not_Null (Low) then
            return Binary.Make
              (Binary.Equal_Op,
               Call
                 (Member (Sym, """check_range""", From, Pos),
                  Lists.Make ((Name, Low, High)), Pos),
               Copy_Tree (Name), Source_Pos => Pos);
         end if;
      end if;
      return Standard_True (Pos);
   end Param_Check;

end PSC.Trees.Semantics.Strict_Ada;
