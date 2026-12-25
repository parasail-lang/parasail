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

with PSC.Trees.Binary;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Param_Decl;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Type_Decl;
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
         if Prefix_Sym = null then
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

      function Module_Name (Region : Region_Ptr) return Optional_Tree is
      --  Return the name of the package with the given region, or a null
      --  tree if the region is not that of a package
      begin
         if Region = null or else Region.Kind /= Module_Region_Kind
           or else Region.Associated_Symbol = null
         then
            return Null_Optional_Tree;
         end if;
         declare
            Prefix : constant Optional_Tree :=
              Module_Name (Region.Associated_Symbol.Enclosing_Region);
            Name : constant Optional_Tree := Identifier.Make
              (Region.Associated_Symbol.Str, Pos);
         begin
            return
              (if Is_Null (Prefix) then Name
               else Selection.Make (Prefix => Prefix, Selector => Name));
         end;
      end Module_Name;

      Name : constant Optional_Tree := Identifier.Make (Sym.Str, Pos);
      Prefix : Optional_Tree;
   begin
      if not Region_Encloses_Region
        (Encloser => Sym.Enclosing_Region, Enclosed => From)
      then
         Prefix := Module_Name (Sym.Enclosing_Region);
         if Not_Null (Prefix) then
            return Selection.Make (Prefix => Prefix, Selector => Name);
         end if;
      end if;
      return Name;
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

   function Default_Value
     (Sym : Sym_Ptr; From : Region_Ptr; Pos : Position;
      Bounds_Sym : Sym_Ptr := null; Dimension : Positive := 1)
      return Optional_Tree is
      Bounds_From : constant Sym_Ptr :=
        (if Bounds_Sym = null then Sym else Bounds_Sym);
      Init : Sym_Ptr;
   begin
      if Sym = null then
         return Null_Optional_Tree;
      elsif Is_Array (Sym) then
         declare
            Low : Optional_Tree :=
              Bound (Bounds_From, "First", Dimension, From, Pos);
            High : Optional_Tree :=
              Bound (Bounds_From, "Last", Dimension, From, Pos);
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
                 (Row, From, Pos, Bounds_From, Dimension + 1)
               else Default_Value (Comp_Sym, From, Pos));
            if Is_Null (Comp_Value) then
               Comp_Value := Id ("null", Pos);
            end if;
            return Call
              (Member (Sym, "Create", From, Pos),
               Lists.Make ((Interval (Low, High, Pos), Comp_Value)), Pos);
         end;
      end if;

      Init := Find (Sym, "Init");
      if Init /= null and then not Crosses_New_Type (Sym, "Init") then
         return Call (Reference_To (Init, From, Pos), Lists.Empty_List, Pos);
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
         end if;
         return Result;
      end Value;

      function Is_Others (OT : Optional_Tree) return Boolean is
        (Tree_Ptr_Of (OT).all in Reference.Tree
         and then Is_Box (Reference.Tree (Tree_Ptr_Of (OT).all).Key));

      procedure Add_Choice (Choice, Comp_Value : Optional_Tree) is
      --  Add the components for a choice to Result
         Func : constant Optional_Tree :=
           Member (Sym, "Put_Range", From, Pos);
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
            Result := Call
              (Func,
               Lists.Make
                 ((Result,
                   Binary.Tree (Tree_Ptr_Of (Choice).all).Left_Operand,
                   Binary.Tree (Tree_Ptr_Of (Choice).all).Right_Operand,
                   Comp_Value)), Pos);
         else
            Choice_Sym := Type_Symbol (Choice, From);
            if Choice_Sym /= null then
               Result := Call
                 (Func,
                  Lists.Make
                    ((Result,
                      Bound_Or_Base (Choice_Sym, "First", From, Pos),
                      Bound_Or_Base (Choice_Sym, "Last", From, Pos),
                      Comp_Value)), Pos);
            else
               Result := Call
                 (Member (Sym, "Put_One", From, Pos),
                  Lists.Make ((Result, Choice, Comp_Value)), Pos);
            end if;
         end if;
      end Add_Choice;

   begin  --  Array_Aggregate
      Result :=
        Call (Member (Sym, """[]""", From, Pos), Lists.Empty_List, Pos);

      --  "others" fills the whole array first
      for I in 1 .. Lists.Length (Operands) loop
         if Is_Others (Lists.Nth_Element (Operands, I)) then
            if Is_Null (Low_Bound) or else Is_Null (High_Bound) then
               return Null_Optional_Tree;
            end if;
            Result := Call
              (Member (Sym, "Create", From, Pos),
               Lists.Make
                 ((Interval (Low_Bound, High_Bound, Pos),
                   Value
                     (Reference.Tree
                        (Tree_Ptr_Of (Lists.Nth_Element (Operands, I)).all)
                          .Referent))), Pos);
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

   function Membership
     (Value, Choices : Optional_Tree; From : Region_Ptr; Pos : Position)
      return Optional_Tree is
      Sym : Sym_Ptr;
      Low, High : Optional_Tree;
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
      else
         Sym := Type_Symbol (Choices, From);
         if Sym = null then
            return Binary.Make
              (Binary.Equal_Op, Value, Choices, Source_Pos => Pos);
         end if;
         Low := Bound (Sym, "First", 0, From, Pos);
         High := Bound (Sym, "Last", 0, From, Pos);
         if Is_Null (Low) and then Is_Null (High) then
            --  TBD: Check array bounds, discriminants and tags
            return Id ("#True", Pos);
         end if;
      end if;

      if Is_Null (High) then
         return Binary.Make (Binary.GEQ_Op, Value, Low, Source_Pos => Pos);
      end if;
      return Binary.Make
        (Binary.And_Then_Op,
         Binary.Make (Binary.GEQ_Op, Value, Low, Source_Pos => Pos),
         Binary.Make
           (Binary.LEQ_Op, Copy_Tree (Value), High, Source_Pos => Pos),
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

end PSC.Trees.Semantics.Strict_Ada;
