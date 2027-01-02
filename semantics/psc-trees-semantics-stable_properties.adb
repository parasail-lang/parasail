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
with PSC.Trees.Binary;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Module;
with PSC.Trees.Param_Decl;
with PSC.Trees.Property;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Type_Decl;
with PSC.Trees.Unary;
with PSC.Trees.Semantics.Globals;
with PSC.Trees.Semantics.Info;
with PSC.Trees.Semantics.Instances;
with PSC.Trees.Semantics.Interface_Rules;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Stable_Properties is

   use Symbols;
   use Strict_Ada;
   use type Param_Decl.Param_Kind;
   use type Source_Positions.Source_Position;
   use type Package_Part;
   use type Unary.Unary_Operator_Enum;

   Stable_Suffix : constant String := "@Stable";

   function Is_Hidden (Sym : Sym_Ptr) return Boolean is
     (for some C of Sym_Name (Sym) => C = '@');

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

   function Properties_Of
     (Op : Operation.Tree; Op_Sym, T : Sym_Ptr; Is_Class : Boolean)
      return Property_Vectors.Vector is
   --  Return the stable property functions of the subprogram Op for type T,
   --  RM 7.3.4 (18/5 .. 23/5)
      Value  : constant Optional_Tree := Aspect_Value
        (Op_Sym, (if Is_Class then Class_Wide_Key else Specific_Key));
      Items  : constant Lists.List := Items_Of (Value);
      Result : Property_Vectors.Vector;
      Func   : Sym_Ptr;
      Count  : Natural;
   begin
      if Is_Null (Value) then
         return Properties_Of (T, Is_Class);
      elsif Is_Not (Lists.Nth_Element (Items, 1)) then
         Result := Properties_Of (T, Is_Class);
      end if;
      for I in 1 .. Lists.Length (Items) loop
         declare
            Item : constant Optional_Tree := Lists.Nth_Element (Items, I);
         begin
            Find (Name_In (Item), T, Op_Sym.Enclosing_Region, Func, Count);
            if Func = null then
               null;
            elsif Is_Not (Item) then
               for J in reverse 1 .. Result.Last_Index loop
                  if Result (J).Func = Func then
                     Result.Delete (J);
                  end if;
               end loop;
            else
               Result.Append ((Item, Func));
            end if;
         end;
      end loop;
      return Result;
   end Properties_Of;

   function Occurs
     (Func, T : Sym_Ptr; Expr : Optional_Tree; From : Region_Ptr)
      return Boolean is
   --  Return True if a name in Expr denotes Func, a property function of T

      function Is_Literal (Arg : Optional_Tree) return Boolean is
      --  Return True for a literal, which has no type of its own
        (Tree_Ptr_Of (Arg).all in Identifier.Tree
         and then Strings.To_String
           (Identifier.Tree (Tree_Ptr_Of (Arg).all).Str) (1) in
              '"' | ''' | '0' .. '9');

      function Denotes (Name : Optional_Tree; Args : Lists.List;
                        Is_Call : Boolean) return Boolean is
      --  Return True if Name denotes Func in a call with Args, or on its own
         Sym  : Sym_Ptr;
         Next : Sym_Ptr;
         Is_Overloaded : Boolean := False;

         function Is_Of_Type (Its_Type : Sym_Ptr) return Boolean is
         --  Return True if an operand of Its_Type can be passed to Func
           (Its_Type = null
            or else Ancestors (Declared_Type (Its_Type)).Contains (T)
            or else Ancestors (T).Contains (Declared_Type (Its_Type)));
      begin
         if Tree_Ptr_Of (Simple_Name (Name)).all not in Identifier.Tree
           or else Subtree_Image (Simple_Name (Name)) /= Sym_Name (Func)
         then
            return False;
         end if;
         Sym := Name_Symbol (Name, From);
         if Sym = null then
            --  X.F for an object X of the type, or an inherited function
            return
              (if Not_Null (Prefix_Of (Name))
               then Is_Tagged (T)
                 and then Is_Of_Type (Extended_Type (Prefix_Of (Name), From))
                 and then Component
                   (T, Copy_Tree (Simple_Name (Name))) = null
               else Is_Call and then Lists.Length (Args) = 1
                 and then Is_Of_Type
                   (Extended_Type (Lists.Nth_Element (Args, 1), From)));
         elsif Sym.Kind /= Operation_Sym_Kind then
            return False;
         end if;
         Next := Sym;
         while Next /= null and then Next /= Func loop
            Next := Next_Homonym_In_Region (Next);
         end loop;
         if Next = null and then Same_Region (Func, T) then
            return False;
         end if;
         Is_Overloaded := Next /= Sym
           or else Next_Homonym_In_Region (Next) /= null;
         if not Is_Overloaded or else not Is_Call then
            return True;
         elsif Lists.Length (Args) /= 1
           or else (Is_Literal (Lists.Nth_Element (Args, 1))
                    and then Has_Module (T, Must_Be_Tagged => False))
         then
            return False;
         end if;
         return Is_Of_Type
           (Extended_Type (Lists.Nth_Element (Args, 1), From));
      end Denotes;

      Nothing : Lists.List;
   begin
      if Is_Null (Expr) then
         return False;
      end if;
      declare
         E : Trees.Tree'Class renames Tree_Ptr_Of (Expr).all;
      begin
         if E in Identifier.Tree | Selection.Tree | Qualified_Name.Tree
           and then Denotes (Expr, Nothing, Is_Call => False)
         then
            return True;
         elsif E in Selection.Tree then
            return Occurs (Func, T, Selection.Tree (E).Prefix, From);
         elsif E in Invocation.Tree
           and then Not_Null (Invocation.Tree (E).Prefix)
           and then Tree_Ptr_Of (Invocation.Tree (E).Prefix).all in
             Identifier.Tree | Selection.Tree | Qualified_Name.Tree
         then
            return Denotes (Invocation.Tree (E).Prefix,
                            Invocation.Tree (E).Operands, Is_Call => True)
              or else
                (for some I in 1 .. Lists.Length (Invocation.Tree (E).Operands)
                   => Occurs
                     (Func, T,
                      Lists.Nth_Element (Invocation.Tree (E).Operands, I),
                      From));
         end if;
         return (for some I in 1 .. Num_Operands (E) =>
                   Occurs (Func, T, Nth_Operand (E, I), From));
      end;
   end Occurs;

   function Is_Null_Procedure (Op : Operation.Tree) return Boolean is
   --  Return True if Op is a null procedure in a package specification
     (Op.Is_Def and then not Op.Is_Inherited
      and then Op.Place in Visible_Part | Private_Part
      and then not Op.Is_Expression_Function
      and then not Op.Is_Renaming_As_Body);

   function Tests
     (Op : Operation.Tree; Op_Sym : Sym_Ptr; From : Region_Ptr;
      Is_Class : Boolean;
      Is_Excluded : not null access function (Func, T : Sym_Ptr)
        return Boolean) return Optional_Tree is
   --  Return F (P) in F (P)'Old and then ... for the stable property
   --  functions F and the parameters P of Op that have to be checked
      Pos    : constant Source_Positions.Source_Position :=
        Find_Source_Pos (Op.Name);
      Result : Optional_Tree;

      function Is_Stable (T : Sym_Ptr) return Boolean is
        ((for some P of Properties_Of (T, False) => P.Func = Op_Sym)
         or else
           (for some P of Properties_Of (T, True) => P.Func = Op_Sym));

      function Has_Null_Global return Boolean is
        (Op_Sym.Sem_Info /= null
         and then Op_Sym.Sem_Info.all in Info.Operation_Semantic_Info'Class
         and then Globals.Is_Null (Info.Operation_Sem_Ptr (Op_Sym.Sem_Info)));

      procedure Add (Func, T : Sym_Ptr; Name, Param : Optional_Tree) is
         Prefix : constant Optional_Tree :=
           (if Same_Region (Func, T)
              or else Not_Null (Class_Mark (Param_Type (Lists.Nth_Element
                (Operation.Tree (Op_Of (Func).all).Operation_Inputs, 1))))
            then Reference_To (Func, From, Pos)
            else Identifier.Make
              (Identifier.Tree
                 (Tree_Ptr_Of (Simple_Name (Name)).all).Str, Pos));

         function Its_Call return Optional_Tree is
           (Call (Copy_Tree (Prefix),
                  Lists.Make ((1 => Identifier.Make
                    (Identifier.Tree (Tree_Ptr_Of (Param).all).Str, Pos))),
                  Pos));

         Test : constant Optional_Tree := Binary.Make
           (Operator => Binary.In_Op,
            Left_Operand => Its_Call,
            Right_Operand => Property.Make
              (Operand => Its_Call,
               Property_Id => Identifier.Make
                 (Strings.String_Lookup ("@Old"), Pos),
               Source_Pos => Pos),
            Source_Pos => Pos);
      begin
         Result :=
           (if Is_Null (Result) then Test
            else Binary.Make
              (Operator => Binary.And_Then_Op,
               Left_Operand => Result,
               Right_Operand => Test,
               Source_Pos => Pos));
      end Add;
   begin
      for T of Primitive_Of (Op, Op_Sym) loop
         declare
            Funcs : constant Property_Vectors.Vector :=
              Properties_Of (Op, Op_Sym, T, Is_Class);
         begin
            if not Funcs.Is_Empty and then not Is_Stable (T) then
               for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
                  declare
                     Param : Param_Decl.Tree renames Param_Decl.Tree
                       (Tree_Ptr_Of
                          (Lists.Nth_Element (Op.Operation_Inputs, I)).all);
                  begin
                     if Param.Kind not in
                         Param_Decl.Out_Param | Param_Decl.Ref_Out_Param
                       and then Not_Null (Param.Name)
                       and then Is_Null (Class_Mark (Param.Param_Type))
                       and then Declared_Type
                         (Type_Symbol
                            (Param.Param_Type, Op_Sym.Enclosing_Region)) = T
                       and then
                         (Param_Decl.Param_Is_Var (Param.Kind)
                          or else not Has_Null_Global)
                     then
                        for P of Funcs loop
                           if not Is_Excluded (P.Func, T) then
                              Add (P.Func, T, P.Name, Param.Name);
                           end if;
                        end loop;
                     end if;
                  end;
               end loop;
            end if;
         end;
      end loop;
      return Result;
   end Tests;

   function Specific_Test
     (Op : Operation.Tree; Op_Sym : Sym_Ptr; Op_Region : Region_Ptr)
      return Optional_Tree is

      function In_Post (Func, T : Sym_Ptr) return Boolean is
      --  Return True if the explicit postcondition has Func
      begin
         for I in 1 .. Lists.Length (Op.Aspects) loop
            declare
               Aspect : Reference.Tree renames Reference.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Op.Aspects, I)).all);
            begin
               if Lower (Subtree_Image (Aspect.Key)) = "post"
                 and then Occurs (Func, T, Aspect.Referent, Op_Region)
               then
                  return True;
               end if;
            end;
         end loop;
         return False;
      end In_Post;
   begin
      if Op_Sym = null or else Op.Post_Is_Ignored
        or else Is_Hidden (Op_Sym) or else Is_Null_Procedure (Op)
      then
         return Null_Optional_Tree;
      end if;
      return Tests (Op, Op_Sym, Op_Region, False, In_Post'Access);
   end Specific_Test;

   function Class_Wide_Test (Op_Sym : Sym_Ptr) return Optional_Tree is

      Op : Operation.Tree renames Operation.Tree (Op_Of (Op_Sym).all);

      function In_Post (Func, T : Sym_Ptr) return Boolean is
      --  Return True if Func, or a function that it overrides, occurs in a
      --  class-wide postcondition that applies to the operation
         Funcs : Sym_Vectors.Vector;
         Found : Boolean := False;

         procedure Add (Sym : Sym_Ptr) is
         begin
            Funcs.Append (Sym);
         end Add;

         procedure Check (Sym : Sym_Ptr) is
            Expr : constant Optional_Tree := Aspect_Value (Sym, "Post@Class");
            Region : Region_Ptr := Sym.Enclosing_Region;
            Mark : Optional_Tree;
         begin
            if Found or else Is_Null (Expr) then
               return;
            end if;
            if Sym.Sem_Info /= null
              and then Sym.Sem_Info.all in Info.Operation_Semantic_Info'Class
              and then Info.Operation_Sem_Ptr (Sym.Sem_Info).Nested_Region
                /= null
            then
               Region := Info.Operation_Sem_Ptr (Sym.Sem_Info).Nested_Region;
            end if;
            for F of Funcs loop
               Mark := Param_Type (Lists.Nth_Element
                 (Operation.Tree (Op_Of (F).all).Operation_Inputs, 1));
               Found := Found or else Occurs
                 (F, Declared_Type (Type_Symbol
                    ((if Not_Null (Class_Mark (Mark)) then Class_Mark (Mark)
                      else Mark), F.Enclosing_Region)), Expr, Region);
            end loop;
         end Check;
      begin
         Add (Func);
         Visit_Overridden (Func, Add'Access);
         Check (Op_Sym);
         Visit_Overridden (Op_Sym, Check'Access);
         return Found;
      end In_Post;
   begin
      if Op.Class_Post_Is_Ignored or else Is_Hidden (Op_Sym) then
         return Null_Optional_Tree;
      end if;
      return Tests (Op, Op_Sym, Op_Sym.Enclosing_Region, True, In_Post'Access);
   end Class_Wide_Test;

   function Inherited_Operations
     (Decls, Private_Decls : Lists.List; From : Region_Ptr;
      Types : out Lists.List) return Lists.List
   is
      Result : Lists.List;

      function Mark_Of (Output : Optional_Tree) return Optional_Tree is
        (if Tree_Ptr_Of (Output).all in Param_Decl.Tree
         then Param_Type (Output) else Output);

      function Is_Mark_Of (Mark : Optional_Tree; Old, A : Sym_Ptr)
        return Boolean is
      --  Return True if Mark, in the declaration of Old, denotes type A
        (Not_Null (Mark) and then Is_Null (Class_Mark (Mark))
         and then Declared_Type
           (Type_Symbol (Mark, Old.Enclosing_Region)) = A);

      function Same_Profile (Left, Right, Left_Type, Right_Type : Sym_Ptr)
        return Boolean is
      --  Return True if Left, an operation of Left_Type, has the name and the
      --  parameters of Right, for Right_Type.  Types that are not known are
      --  assumed to be the same.
         Left_Op  : Operation.Tree renames Operation.Tree (Op_Of (Left).all);
         Right_Op : Operation.Tree renames Operation.Tree (Op_Of (Right).all);

         function Same (L, R : Optional_Tree) return Boolean is
            L_Type : constant Sym_Ptr :=
              Declared_Type (Type_Symbol (L, Left.Enclosing_Region));
            R_Type : constant Sym_Ptr :=
              Declared_Type (Type_Symbol (R, Right.Enclosing_Region));
         begin
            return L_Type = null or else R_Type = null
              or else L_Type = R_Type
              or else (L_Type = Left_Type and then R_Type = Right_Type);
         end Same;
      begin
         return Sym_Name (Left) = Sym_Name (Right)
           and then Lists.Length (Left_Op.Operation_Inputs) =
             Lists.Length (Right_Op.Operation_Inputs)
           and then Lists.Length (Left_Op.Operation_Outputs) =
             Lists.Length (Right_Op.Operation_Outputs)
           and then
             (for all I in 1 .. Lists.Length (Left_Op.Operation_Inputs) =>
                Same
                  (Param_Type
                     (Lists.Nth_Element (Left_Op.Operation_Inputs, I)),
                   Param_Type
                     (Lists.Nth_Element (Right_Op.Operation_Inputs, I))))
           and then
             (for all I in 1 .. Lists.Length (Left_Op.Operation_Outputs) =>
                Same
                  (Mark_Of (Lists.Nth_Element (Left_Op.Operation_Outputs, I)),
                   Mark_Of
                     (Lists.Nth_Element (Right_Op.Operation_Outputs, I))));
      end Same_Profile;

      procedure Add_Operations (Decl : Optional_Tree; T : Sym_Ptr) is
         Pos : constant Source_Positions.Source_Position :=
           Find_Source_Pos (Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Name);
         Marker : constant Sym_Ptr :=
           (if Hidden (T, "Stable") /= null then Hidden (T, "Stable")
            else Hidden (T, "Stable_Class"));
         Mark_Op : Operation.Tree renames
           Operation.Tree (Op_Of (Marker).all);
         Seen, Seen_Types : Sym_Vectors.Vector;
         --  The operations of the nearer ancestors, and their types

         function Is_Overridden (Old, A : Sym_Ptr) return Boolean is
            Next : Sym_Ptr := Lookup_In_Region (T.Enclosing_Region, Old.Str);
         begin
            while Next /= null loop
               if Is_Operation (Next) and then Is_For (Next, T)
                 and then Same_Profile (Old, Next, A, T)
               then
                  return True;
               end if;
               Next := Next_Homonym_In_Region (Next);
            end loop;
            for I in 1 .. Seen.Last_Index loop
               if Same_Profile (Old, Seen (I), A, Seen_Types (I)) then
                  return True;
               end if;
            end loop;
            --  Those of the private part are not known yet
            return
              (for some I in 1 .. Lists.Length (Private_Decls) =>
                 Not_Null (Lists.Nth_Element (Private_Decls, I))
                 and then Tree_Ptr_Of
                   (Lists.Nth_Element (Private_Decls, I)).all in Operation.Tree
                 and then Subtree_Image (Operation.Tree (Tree_Ptr_Of
                   (Lists.Nth_Element (Private_Decls, I)).all).Name) =
                     Sym_Name (Old)
                 and then Lists.Length (Operation.Tree (Tree_Ptr_Of
                   (Lists.Nth_Element (Private_Decls, I)).all)
                      .Operation_Inputs) =
                   Lists.Length
                     (Operation.Tree (Op_Of (Old).all).Operation_Inputs));
         end Is_Overridden;

         function Has_Checks (Old, A : Sym_Ptr) return Boolean is
         --  Return True if a parameter of Old might have to be checked
            Op : Operation.Tree renames Operation.Tree (Op_Of (Old).all);
            Has_Null_Global : constant Boolean :=
              Old.Sem_Info /= null
              and then Old.Sem_Info.all in Info.Operation_Semantic_Info'Class
              and then Globals.Is_Null (Info.Operation_Sem_Ptr (Old.Sem_Info));
         begin
            return
              (for some I in 1 .. Lists.Length (Op.Operation_Inputs) =>
                 Is_Mark_Of
                   (Param_Type (Lists.Nth_Element (Op.Operation_Inputs, I)),
                    Old, A)
                 and then Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                   (Op.Operation_Inputs, I)).all).Kind not in
                      Param_Decl.Out_Param | Param_Decl.Ref_Out_Param
                 and then
                   (not Has_Null_Global
                    or else Param_Decl.Param_Is_Var
                      (Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                         (Op.Operation_Inputs, I)).all).Kind)));
         end Has_Checks;

         procedure Add (Old, A : Sym_Ptr) is
            Old_Op : Operation.Tree renames Operation.Tree (Op_Of (Old).all);
            New_Op : Optional_Tree;
            Actuals : Lists.List;
            Its_Call : Optional_Tree;
            Returns_A : Boolean := False;

            function New_Name (Name : Strings.U_String)
              return Strings.U_String is
               Sym : constant Sym_Ptr := Name_Symbol
                 (Identifier.Make (Name, Pos), Old.Enclosing_Region);
            begin
               return
                 (if Sym = null then Name
                  else Identifier.Tree (Tree_Ptr_Of
                    (Reference_To (Sym, From, Pos)).all).Str);
            end New_Name;

            function New_Mark (Mark : Optional_Tree) return Optional_Tree is
              (if Is_Mark_Of (Mark, Old, A) then Identifier.Make (T.Str, Pos)
               else Instances.Renamed_Copy
                 (Mark, New_Name'Unrestricted_Access));
         begin
            if Lists.Length (Old_Op.Operation_Outputs) = 1 then
               Returns_A := Is_Mark_Of
                 (Mark_Of (Lists.Nth_Element (Old_Op.Operation_Outputs, 1)),
                  Old, A);
            end if;
            if Returns_A and then Is_Tagged (T) then
               return;
            end if;
            New_Op := Instances.Copy_Unanalyzed (Old.Definition);
            declare
               Op : Operation.Tree renames
                 Operation.Tree (Tree_Ptr_Of (New_Op).all);
            begin
               for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
                  declare
                     Param : Param_Decl.Tree renames Param_Decl.Tree
                       (Tree_Ptr_Of
                          (Lists.Nth_Element (Op.Operation_Inputs, I)).all);
                     Mark : constant Optional_Tree := Param.Param_Type;
                     Name : Optional_Tree;
                  begin
                     if Declared_Type
                       (Designated_By (Mark, Old.Enclosing_Region)) = A
                     then
                        --  An access parameter that controls dispatching
                        return;
                     end if;
                     Param.Param_Type := New_Mark (Mark);
                     Param.Param_Default := Instances.Renamed_Copy
                       (Param.Param_Default, New_Name'Unrestricted_Access);
                     Name := Identifier.Make
                       (Identifier.Tree (Tree_Ptr_Of (Param.Name).all).Str,
                        Pos);
                     Lists.Append
                       (Actuals,
                        (if Is_Mark_Of (Mark, Old, A)
                         then Call (Reference_To (A, From, Pos),
                                    Lists.Make ((1 => Name)), Pos)
                         else Name));
                  end;
               end loop;
               if Lists.Length (Op.Operation_Outputs) = 1 then
                  declare
                     Output : constant Optional_Tree :=
                       Lists.Nth_Element (Op.Operation_Outputs, 1);
                  begin
                     if Tree_Ptr_Of (Output).all in Param_Decl.Tree then
                        Param_Decl.Tree (Tree_Ptr_Of (Output).all)
                          .Param_Type := New_Mark (Mark_Of (Output));
                     else
                        Op.Operation_Outputs :=
                          Lists.Make ((1 => New_Mark (Output)));
                     end if;
                  end;
               end if;
               Its_Call := Call (Reference_To (Old, From, Pos), Actuals, Pos);
               if Returns_A then
                  Its_Call := Call
                    (Identifier.Make (T.Str, Pos),
                     Lists.Make ((1 => Its_Call)), Pos);
               end if;
               Op.Name := Identifier.Make (Old.Str, Pos);
               Op.Is_Def := True;
               Op.Is_Inherited := True;
               Op.Is_Import := False;
               Op.Is_Renaming_As_Body := False;
               Op.Op_Equiv := Null_Optional_Tree;
               Op.Indicator := Operation.Unspecified;
               Op.Aspects := Lists.Empty_List;
               Op.Entry_Check := Null_Optional_Tree;
               Op.Preconditions := Null_Optional_Tree;
               Op.Postconditions := Null_Optional_Tree;
               Op.Has_Class_Contracts := False;
               Op.Has_Stable_Properties := False;
               Op.Has_Invariant_Checks := False;
               Op.Has_Exit_Mark := False;
               Op.Post_Is_Ignored := Mark_Op.Post_Is_Ignored;
               Op.Class_Post_Is_Ignored := Mark_Op.Class_Post_Is_Ignored;
               Op.Place := Tree_Ptr_Of (Decl).Place;
               Op.Is_Expression_Function :=
                 not Lists.Is_Empty (Op.Operation_Outputs);
               Op.Statements :=
                 (if not Op.Is_Expression_Function then Its_Call
                  else Invocation.Make
                    (Kind => Invocation.Class_Aggregate,
                     Prefix => Null_Optional_Tree,
                     Operands => Lists.Make ((1 => Its_Call)),
                     Source_Pos => Pos));
            end;
            Lists.Append (Result, New_Op);
            Lists.Append (Types, Decl);
         end Add;

         A : Sym_Ptr := Declared_Type (Record_Parent (T));
      begin
         for Depth in 1 .. Max_Depth loop
            exit when A = null or else A.Enclosing_Region = null;
            for I in 1 .. Num_Symbols_In_Region (A.Enclosing_Region) loop
               declare
                  Old : constant Sym_Ptr :=
                    Nth_Symbol_In_Region (A.Enclosing_Region, I);
               begin
                  if Is_Operation (Old) and then not Is_Hidden (Old)
                    and then Sym_Name (Old) /= '"' & "=" & '"'
                    and then
                      (Op_Of (Old).Place = Visible_Part
                       or else (Op_Of (Old).Place = Private_Part
                                and then Same_Region (A, T)))
                    and then Is_For (Old, A)
                    and then not Is_Completion
                      (Operation.Tree (Op_Of (Old).all))
                    and then not Is_Overridden (Old, A)
                  then
                     Seen.Append (Old);
                     Seen_Types.Append (A);
                     if not Operation.Tree (Op_Of (Old).all).Is_Abstract
                       and then not
                         (for some P of Properties_Of (T, False) =>
                            P.Func = Old)
                       and then not
                         (for some P of Properties_Of (T, True) =>
                            P.Func = Old)
                       and then Has_Checks (Old, A)
                     then
                        Add (Old, A);
                     end if;
                  end if;
               end;
            end loop;
            A := Declared_Type (Record_Parent (A));
         end loop;
      end Add_Operations;
   begin
      Types := Lists.Empty_List;
      for I in 1 .. Lists.Length (Decls) loop
         declare
            Decl : constant Optional_Tree := Lists.Nth_Element (Decls, I);
            T    : Sym_Ptr;
         begin
            if Not_Null (Decl)
              and then Tree_Ptr_Of (Decl).all in Type_Decl.Tree
            then
               T := Type_Symbol
                 (Type_Decl.Tree (Tree_Ptr_Of (Decl).all).Name, From);
               if T /= null and then T.Enclosing_Region /= null
                 and then Declared_Type (T) = T
                 and then (Hidden (T, "Stable") /= null
                           or else Hidden (T, "Stable_Class") /= null)
               then
                  Add_Operations (Decl, T);
               end if;
            end if;
         end;
      end loop;
      return Result;
   end Inherited_Operations;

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

   function Region_Inside (Op_Sym : Sym_Ptr) return Region_Ptr is
   --  Return the region where the parameters of Op_Sym are visible, if any
     (if Op_Sym.Sem_Info /= null
        and then Op_Sym.Sem_Info.all in Info.Operation_Semantic_Info'Class
        and then Info.Operation_Sem_Ptr (Op_Sym.Sem_Info).Nested_Region
          /= null
      then Info.Operation_Sem_Ptr (Op_Sym.Sem_Info).Nested_Region
      else Op_Sym.Enclosing_Region);

   procedure Check_Recursion
     (Op : Operation.Tree; Op_Sym : Sym_Ptr; From : Region_Ptr)
   is
      Is_Body : constant Boolean := Is_Completion (Op);
      Mark    : Optional_Tree;
      T       : Sym_Ptr;
      Func    : Sym_Ptr;
      Region  : Region_Ptr := From;

      procedure Look_For_Func (Funcs : Property_Vectors.Vector) is
      begin
         for P of Funcs loop
            if P.Func = Op_Sym
              or else (Is_Body and then Sym_Name (P.Func) = Sym_Name (Op_Sym))
            then
               Func := P.Func;
            end if;
         end loop;
      end Look_For_Func;

      procedure Check (Callee : Sym_Ptr; Test : Optional_Tree) is
         Name : constant String := Sym_Name (Func);
      begin
         if Not_Null (Test)
           and then Occurs (Func, T, Test, Callee.Enclosing_Region)
         then
            Sem_Warning
              ("The postcondition of " & Sym_Name (Callee) & " calls " & Name
               & ", a stable property function, which calls "
               & Sym_Name (Callee) & ": this recursion might not end.  "
               & "Add the aspect "
               & (if Lists.Is_Empty (Operation.Tree (Op_Of (Callee).all)
                                       .Operation_Outputs)
                  then "" else """Global => null"" or ")
               & """Stable_Properties => (not " & Name & ")"" to "
               & Sym_Name (Callee),
               Src_Pos => Find_Source_Pos (Op.Name));
         end if;
      end Check;
   begin
      if Is_Null (Op.Statements) or else Op.Is_Inherited
        or else Lists.Length (Op.Operation_Inputs) /= 1
        or else Lists.Length (Op.Operation_Outputs) /= 1
      then
         return;
      end if;
      Mark := Param_Type (Lists.Nth_Element (Op.Operation_Inputs, 1));
      if Not_Null (Class_Mark (Mark)) then
         Mark := Class_Mark (Mark);
      end if;
      T := Declared_Type (Type_Symbol (Mark, From));
      if T = null then
         return;
      end if;
      Look_For_Func (Properties_Of (T, False));
      Look_For_Func (Properties_Of (T, True));
      if Func = null then
         return;
      end if;
      if Op_Sym.Sem_Info /= null
        and then Op_Sym.Sem_Info.all in Info.Operation_Semantic_Info'Class
        and then Info.Operation_Sem_Ptr (Op_Sym.Sem_Info).Body_Region /= null
      then
         Region := Info.Operation_Sem_Ptr (Op_Sym.Sem_Info).Body_Region;
      end if;
      for I in 1 .. Num_Symbols_In_Region (T.Enclosing_Region) loop
         declare
            Callee : constant Sym_Ptr :=
              Nth_Symbol_In_Region (T.Enclosing_Region, I);
         begin
            if Is_Operation (Callee) and then not Is_Hidden (Callee)
              and then Callee /= Func
              and then Primitive_Of
                (Operation.Tree (Op_Of (Callee).all), Callee).Contains (T)
              and then Occurs (Callee, T, Op.Statements, Region)
            then
               Check
                 (Callee, Specific_Test
                    (Operation.Tree (Op_Of (Callee).all), Callee,
                     Region_Inside (Callee)));
               Check (Callee, Class_Wide_Test (Callee));
            end if;
         end;
      end loop;
   end Check_Recursion;

   procedure Check_Renaming
     (Name : Optional_Tree; Op : Operation.Tree; Op_Sym, Renamed : Sym_Ptr)
   is
      function Declared (A : Sym_Ptr) return Sym_Ptr is
      --  Return the symbol next to type A for the renamed subprogram, or null.
      --  Renamed itself can be a copy, in another region.
         Next : Sym_Ptr := Lookup_In_Region (A.Enclosing_Region, Renamed.Str);
      begin
         while Next /= null loop
            exit when Is_Operation (Next)
              and then Find_Source_Pos (Next.Definition) =
                Find_Source_Pos (Renamed.Definition);
            Next := Next_Homonym_In_Region (Next);
         end loop;
         return Next;
      end Declared;

      function Is_Primitive_Of (A : Sym_Ptr) return Boolean is
        (Declared (A) /= null
         and then Primitive_Of
           (Operation.Tree (Op_Of (Renamed).all), Declared (A)).Contains (A));

      function Same_Functions (T : Sym_Ptr; Is_Class : Boolean)
        return Boolean is
      --  Return True if both have the same stable property functions
         Left  : constant Property_Vectors.Vector :=
           Properties_Of (Op, Op_Sym, T, Is_Class);
         Right : constant Property_Vectors.Vector := Properties_Of
           (Operation.Tree (Op_Of (Renamed).all), Declared (T), T, Is_Class);
      begin
         return
           (for all P of Left =>
              (for some Q of Right => P.Func = Q.Func))
           and then
             (for all P of Right =>
                (for some Q of Left => P.Func = Q.Func));
      end Same_Functions;
   begin
      if Op_Sym = null or else Renamed = null
        or else Op_Sym.Enclosing_Region = null
        or else Is_In_Instance (Op_Sym.Enclosing_Region)
        or else not Is_Operation (Renamed)
      then
         return;
      end if;
      for T of Primitive_Of (Op, Op_Sym) loop
         if not Properties_Of (T, False).Is_Empty
           or else not Properties_Of (T, True).Is_Empty
         then
            if not (for some A of Ancestors (T) => Is_Primitive_Of (A)) then
               Sem_Error
                 (Name, "The renamed subprogram must be a primitive "
                  & "subprogram of " & Sym_Name (T) & ", as "
                  & Sym_Name (Op_Sym) & " is one and the type has stable "
                  & "properties");
            elsif Is_Primitive_Of (T)
              and then not
                (Same_Functions (T, False) and then Same_Functions (T, True))
            then
               Sem_Error
                 (Name, Sym_Name (Op_Sym) & " must have the same stable "
                  & "property functions as the renamed subprogram");
            end if;
         end if;
      end loop;
   end Check_Renaming;

   procedure Check_Aspects
     (Op : Operation.Tree; Op_Sym : Sym_Ptr; From : Region_Ptr) is
   begin
      if Op_Sym = null then
         return;
      end if;
      if not Is_In_Instance (From) then
         Check_Recursion (Op, Op_Sym, From);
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
