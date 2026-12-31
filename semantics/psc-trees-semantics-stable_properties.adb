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
with PSC.Strings;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Module;
with PSC.Trees.Param_Decl;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Unary;
with PSC.Trees.Semantics.Interface_Rules;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Stable_Properties is

   use Symbols;
   use Strict_Ada;
   use type Package_Part;
   use type Unary.Unary_Operator_Enum;

   Stable_Suffix : constant String := "@Stable";
   Class_Suffix  : constant String := "@Stable_Class";

   Max_Depth : constant := 50;
   --  Limit for chains of types, in case one is derived from itself

   package Sym_Vectors is new Ada.Containers.Vectors (Positive, Sym_Ptr);

   function Lower (Str : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Op_Of (Sym : Sym_Ptr) return Tree_Ptr is
     (Tree_Ptr_Of (Sym.Definition));

   function Is_Operation (Sym : Sym_Ptr) return Boolean is
     (Sym /= null and then Sym.Kind = Operation_Sym_Kind
      and then Not_Null (Sym.Definition)
      and then Op_Of (Sym).all in Operation.Tree);

   function Same_Region (Left, Right : Sym_Ptr) return Boolean is
     (Left.Enclosing_Region /= null and then Right.Enclosing_Region /= null
      and then Left.Enclosing_Region.Syms = Right.Enclosing_Region.Syms);

   function Ancestors (T : Sym_Ptr) return Sym_Vectors.Vector is
   --  Return T, its ancestors, and their progenitors, the nearest ones first
      Result : Sym_Vectors.Vector;
      Next   : Positive := 1;

      procedure Add (Sym : Sym_Ptr) is
      begin
         if Sym /= null and then not Result.Contains (Sym) then
            Result.Append (Sym);
         end if;
      end Add;
   begin
      Add (T);
      while Next <= Result.Last_Index and then Next <= Max_Depth loop
         declare
            Sym : constant Sym_Ptr := Result (Next);
         begin
            Add (Declared_Type (Record_Parent (Sym)));
            for I in 1 .. Num_Progenitors (Sym) loop
               Add (Declared_Type (Progenitor (Sym, I)));
            end loop;
         end;
         Next := Next + 1;
      end loop;
      return Result;
   end Ancestors;

   function Simple_Name (Name : Optional_Tree) return Optional_Tree is
     (if Tree_Ptr_Of (Name).all in Selection.Tree
      then Selection.Tree (Tree_Ptr_Of (Name).all).Selector
      elsif Tree_Ptr_Of (Name).all in Qualified_Name.Tree
      then Qualified_Name.Tree (Tree_Ptr_Of (Name).all).Id
      else Name);

   function Prefix_Of (Name : Optional_Tree) return Optional_Tree is
     (if Tree_Ptr_Of (Name).all in Selection.Tree
      then Selection.Tree (Tree_Ptr_Of (Name).all).Prefix
      elsif Tree_Ptr_Of (Name).all in Qualified_Name.Tree
      then Qualified_Name.Tree (Tree_Ptr_Of (Name).all).Prefix
      else Null_Optional_Tree);

   function Is_Property_Function
     (Sym, T : Sym_Ptr; Its_Ancestors : Sym_Vectors.Vector) return Boolean is
   --  Return True if Sym is a function with a single parameter that is of
   --  type T, or of a class-wide type that covers the first of Its_Ancestors
      Param : Optional_Tree;
   begin
      if not Is_Operation (Sym) then
         return False;
      end if;
      declare
         Op : Operation.Tree renames Operation.Tree (Op_Of (Sym).all);
      begin
         if Lists.Length (Op.Operation_Inputs) /= 1
           or else Lists.Length (Op.Operation_Outputs) /= 1
           or else Is_Completion (Op)
         then
            return False;
         end if;
         Param := Param_Type (Lists.Nth_Element (Op.Operation_Inputs, 1));
         return Not_Null (Param)
           and then
             (if Not_Null (Class_Mark (Param))
              then Its_Ancestors.Contains
                (Declared_Type
                   (Type_Symbol (Class_Mark (Param), Sym.Enclosing_Region)))
              else Declared_Type
                (Type_Symbol (Param, Sym.Enclosing_Region)) = T);
      end;
   end Is_Property_Function;

   procedure Find
     (Name : Optional_Tree; T : Sym_Ptr; From : Region_Ptr;
      Func : out Sym_Ptr; Count : out Natural) is
   --  Find the property function of T that Name denotes in region From, and
   --  set Count to their number.  Func is null if there is none.
      Its_Ancestors : constant Sym_Vectors.Vector := Ancestors (T);

      procedure Visit (First, Its_Type : Sym_Ptr) is
         Next : Sym_Ptr := First;
      begin
         while Next /= null loop
            if Is_Property_Function (Next, Its_Type, Its_Ancestors) then
               Count := Count + 1;
               if Func = null then
                  Func := Next;
               end if;
            end if;
            Next := Next_Homonym_In_Region (Next);
         end loop;
      end Visit;

      Simple : constant Optional_Tree := Simple_Name (Name);
   begin
      Func := null;
      Count := 0;
      if Tree_Ptr_Of (Simple).all not in Identifier.Tree then
         return;
      end if;
      Visit (Name_Symbol (Name, From), T);
      if Not_Null (Prefix_Of (Name)) then
         --  An inherited function is declared where T is
         declare
            Prefix : constant Sym_Ptr := Name_Symbol (Prefix_Of (Name), From);
         begin
            if Prefix = null or else Prefix.Nested_Region = null
              or else Prefix.Nested_Region.Syms /= T.Enclosing_Region.Syms
            then
               return;
            end if;
         end;
      end if;
      for A of Its_Ancestors loop
         exit when Count > 0;
         if A.Enclosing_Region /= null then
            Visit
              (Lookup_In_Region
                 (A.Enclosing_Region,
                  Identifier.Tree (Tree_Ptr_Of (Simple).all).Str), A);
         end if;
      end loop;
   end Find;

   function Is_Primitive (Sym, T : Sym_Ptr) return Boolean is
   --  Return True if Sym, which has a parameter or result of type T or of an
   --  ancestor of it, is a primitive subprogram of that type
      Result : Boolean := False;

      procedure Note (Old : Sym_Ptr) is
      begin
         Result := True;
      end Note;
   begin
      if (for some A of Ancestors (T) => Same_Region (Sym, A)) then
         if Operation.Tree (Op_Of (Sym).all).Place in
           Visible_Part | Private_Part
         then
            return True;
         end if;
         Visit_Overridden (Sym, Note'Access);
      end if;
      return Result;
   end Is_Primitive;

   function Problem
     (Name : Optional_Tree; T : Sym_Ptr; Func : Sym_Ptr; Count : Natural)
      return String is
   --  Func and Count are the result of Find.  Return what is wrong, or "".
      Image : constant String := Subtree_Image (Name);
   begin
      if Tree_Ptr_Of (Simple_Name (Name)).all not in Identifier.Tree then
         return "The name of a function is expected here";
      elsif Count = 0 then
         return Image & " is not a function with a single parameter of the "
           & "type " & Sym_Name (T);
      elsif Count > 1 then
         return Image & " denotes more than one function with a single "
           & "parameter of the type " & Sym_Name (T);
      end if;
      declare
         Op : Operation.Tree renames Operation.Tree (Op_Of (Func).all);
         Param : Param_Decl.Tree renames Param_Decl.Tree
           (Tree_Ptr_Of (Lists.Nth_Element (Op.Operation_Inputs, 1)).all);
         Output : constant Optional_Tree :=
           Lists.Nth_Element (Op.Operation_Outputs, 1);
         Result_Mark : constant Optional_Tree :=
           (if Tree_Ptr_Of (Output).all in Param_Decl.Tree
            then Param_Type (Output) else Output);
         Result_Type : constant Sym_Ptr := Type_Symbol
           ((if Not_Null (Class_Mark (Result_Mark))
             then Class_Mark (Result_Mark) else Result_Mark),
            Func.Enclosing_Region);
      begin
         if Param_Decl.Param_Is_Var (Param.Kind) then
            return "The parameter of the stable property function " & Image
              & " must have mode in";
         elsif Result_Type /= null
           and then Interface_Rules.Is_Limited (Result_Type)
         then
            return "The stable property function " & Image
              & " must not have a limited result type";
         elsif Is_Null (Class_Mark (Param.Param_Type)) then
            if not Is_Primitive (Func, T) then
               return "The stable property function " & Image
                 & " must be a primitive function of the type "
                 & Sym_Name (T);
            end if;
         elsif not (for some A of Ancestors (T) => Same_Region (Func, A)) then
            return "The stable property function " & Image
              & " must be declared in the same place as the type "
              & Sym_Name (T) & " or an ancestor of it";
         end if;
      end;
      return "";
   end Problem;

   function Aspect_Value (Op_Sym : Sym_Ptr; Key : String)
     return Optional_Tree is
   --  Return the value of the aspect of Op_Sym with the given key, or null
   begin
      if Is_Operation (Op_Sym) then
         declare
            Aspects : constant Lists.List :=
              Operation.Tree (Op_Of (Op_Sym).all).Aspects;
         begin
            for I in 1 .. Lists.Length (Aspects) loop
               declare
                  Aspect : Reference.Tree renames Reference.Tree
                    (Tree_Ptr_Of (Lists.Nth_Element (Aspects, I)).all);
               begin
                  if Subtree_Image (Aspect.Key) = Key then
                     return Aspect.Referent;
                  end if;
               end;
            end loop;
         end;
      end if;
      return Null_Optional_Tree;
   end Aspect_Value;

   function Items_Of (Value : Optional_Tree) return Lists.List is
     (if Is_Null (Value) then Lists.Empty_List
      else Invocation.Tree (Tree_Ptr_Of (Value).all).Operands);
   --  The parser has checked that it is an aggregate

   function Is_Not (Item : Optional_Tree) return Boolean is
     (Tree_Ptr_Of (Item).all in Unary.Tree
      and then Unary.Tree (Tree_Ptr_Of (Item).all).Operator = Unary.Not_Op);

   function Name_In (Item : Optional_Tree) return Optional_Tree is
     (if Is_Not (Item) then Unary.Tree (Tree_Ptr_Of (Item).all).Operand
      else Item);

   function Properties_Of (T : Sym_Ptr; Is_Class : Boolean)
     return Property_Vectors.Vector is
   --  Return the stable property functions of the type T
      Result : Property_Vectors.Vector;
      Marker : constant Sym_Ptr :=
        (if T.Enclosing_Region = null then null
         else Hidden (T, (if Is_Class then "Stable_Class" else "Stable")));
      Items : constant Lists.List :=
        Items_Of (Aspect_Value
          (Marker, (if Is_Class then Class_Wide_Key else Specific_Key)));
      Func  : Sym_Ptr;
      Count : Natural;
   begin
      for I in 1 .. Lists.Length (Items) loop
         Find (Lists.Nth_Element (Items, I), T, Marker.Enclosing_Region,
               Func, Count);
         if Func /= null then
            Result.Append ((Lists.Nth_Element (Items, I), Func));
         end if;
      end loop;
      return Result;
   end Properties_Of;

   function Primitive_Of (Op : Operation.Tree; Op_Sym : Sym_Ptr)
     return Sym_Vectors.Vector is
   --  Return the types for which Op is a primitive subprogram
      Result : Sym_Vectors.Vector;

      procedure Add (Mark : Optional_Tree) is
         Sym : Sym_Ptr;
      begin
         if Is_Null (Mark) or else Not_Null (Class_Mark (Mark)) then
            return;
         end if;
         Sym := Declared_Type (Type_Symbol (Mark, Op_Sym.Enclosing_Region));
         if Sym = null then
            Sym := Declared_Type
              (Designated_By (Mark, Op_Sym.Enclosing_Region));
         end if;
         if Sym /= null and then Same_Region (Sym, Op_Sym)
           and then not Result.Contains (Sym)
           and then Is_Primitive (Op_Sym, Sym)
         then
            Result.Append (Sym);
         end if;
      end Add;
   begin
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         Add (Param_Type (Lists.Nth_Element (Op.Operation_Inputs, I)));
      end loop;
      if Lists.Length (Op.Operation_Outputs) = 1 then
         declare
            Output : constant Optional_Tree :=
              Lists.Nth_Element (Op.Operation_Outputs, 1);
         begin
            Add (if Tree_Ptr_Of (Output).all in Param_Decl.Tree
                 then Param_Type (Output) else Output);
         end;
      end if;
      return Result;
   end Primitive_Of;

   function Is_In_Instance (Region : Region_Ptr) return Boolean is
   --  Return True within an instance, but not in the sample that is used to
   --  check a generic unit
      Next : Region_Ptr := Region;
      Unit : Optional_Tree;
   begin
      for I in 1 .. Max_Depth loop
         exit when Next = null;
         Unit := Package_Tree (Next);
         if Not_Null (Unit)
           and then Not_Null
             (Module.Tree (Tree_Ptr_Of (Unit).all).Instance_Of)
           and then not Module.Tree (Tree_Ptr_Of (Unit).all).Is_Sample
         then
            return True;
         end if;
         Next := Next.Enclosing_Region;
      end loop;
      return False;
   end Is_In_Instance;

   procedure Check_Type_Aspect
     (Value : Optional_Tree; Type_Name : String; From : Region_Ptr) is
      T : constant Sym_Ptr := Declared_Type
        (Type_Symbol
           (Identifier.Make
              (Strings.String_Lookup (Type_Name), Find_Source_Pos (Value)),
            From));
      Items : constant Lists.List := Items_Of (Value);
      Func  : Sym_Ptr;
      Count : Natural;
   begin
      if T = null then
         return;
      end if;
      for I in 1 .. Lists.Length (Items) loop
         declare
            Name : constant Optional_Tree := Lists.Nth_Element (Items, I);
         begin
            Find (Name, T, From, Func, Count);
            if Problem (Name, T, Func, Count) /= "" then
               Sem_Error (Name, Problem (Name, T, Func, Count));
            end if;
         end;
      end loop;
   end Check_Type_Aspect;

   procedure Check_Subprogram_Aspect
     (Op : Operation.Tree; Op_Sym : Sym_Ptr; Key, Value : Optional_Tree;
      From : Region_Ptr) is
      Is_Class : constant Boolean := Subtree_Image (Key) = Class_Wide_Key;
      Types : Sym_Vectors.Vector := Primitive_Of (Op, Op_Sym);
      Items : constant Lists.List := Items_Of (Value);
   begin
      if Is_Class then
         for I in reverse 1 .. Types.Last_Index loop
            if not Is_Tagged (Types (I)) then
               Types.Delete (I);
            end if;
         end loop;
      end if;
      if Types.Is_Empty then
         Sem_Error
           (Key, "The aspect Stable_Properties"
            & (if Is_Class then "'Class" else "")
            & " can only be specified for a type or a primitive subprogram"
            & (if Is_Class then " of a tagged type" else ""));
         return;
      end if;
      for I in 1 .. Lists.Length (Items) loop
         declare
            Item : constant Optional_Tree := Lists.Nth_Element (Items, I);
            Name : constant Optional_Tree := Name_In (Item);
            Func, First_Func : Sym_Ptr;
            Count, First_Count : Natural := 0;
            Found, Is_Stable : Boolean := False;
         begin
            for T of Types loop
               Find (Name, T, From, Func, Count);
               if T = Types.First_Element then
                  First_Func := Func;
                  First_Count := Count;
               end if;
               if Problem (Name, T, Func, Count) = "" then
                  Found := True;
                  for P of Properties_Of (T, False) loop
                     Is_Stable := Is_Stable or else P.Func = Func;
                  end loop;
                  for P of Properties_Of (T, True) loop
                     Is_Stable := Is_Stable or else P.Func = Func;
                  end loop;
               end if;
            end loop;
            if not Found then
               Sem_Error
                 (Name, Problem
                    (Name, Types.First_Element, First_Func, First_Count));
            elsif Is_Not (Item) and then not Is_Stable then
               Sem_Error
                 (Name, Subtree_Image (Name) & " cannot be excluded, since it "
                  & "is not a stable property function of the type "
                  & Sym_Name (Types.First_Element));
            end if;
         end;
      end loop;
   end Check_Subprogram_Aspect;

   procedure Check_Aspects
     (Op : Operation.Tree; Op_Sym : Sym_Ptr; From : Region_Ptr) is
   begin
      if Op_Sym = null or else Lists.Is_Empty (Op.Aspects) then
         return;
      end if;
      for I in 1 .. Lists.Length (Op.Aspects) loop
         declare
            Aspect : Reference.Tree renames Reference.Tree
              (Tree_Ptr_Of (Lists.Nth_Element (Op.Aspects, I)).all);
            Name : constant String := Sym_Name (Op_Sym);
            Last : constant Integer :=
              Ada.Strings.Fixed.Index (Name, Stable_Suffix) - 1;
         begin
            if Subtree_Image (Aspect.Key) in Specific_Key | Class_Wide_Key
              and then not Is_In_Instance (From)
            then
               if Last > 0 then
                  Check_Type_Aspect
                    (Aspect.Referent, Name (Name'First .. Last), From);
               elsif not Is_Completion (Op) then
                  Check_Subprogram_Aspect
                    (Op, Op_Sym, Aspect.Key, Aspect.Referent, From);
               end if;
            end if;
         end;
      end loop;
   end Check_Aspects;

end PSC.Trees.Semantics.Stable_Properties;
