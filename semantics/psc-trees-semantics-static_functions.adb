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

with PSC.Strings;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Lists;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
with PSC.Trees.Property;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Semantics.Loop_Rules;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Static_Functions is

   use PSC.Symbols;

   Mark : constant String := "static";

   function Lower (Str : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Item_Of (Op : Operation.Tree; Name : String)
     return Optional_Tree is
   --  Return "Name => Value" from the aspects of Op, or a null tree
   begin
      for I in 1 .. Lists.Length (Op.Aspects) loop
         if Lower (Subtree_Image (Reference.Tree (Tree_Ptr_Of
           (Lists.Nth_Element (Op.Aspects, I)).all).Key)) = Name
         then
            return Lists.Nth_Element (Op.Aspects, I);
         end if;
      end loop;
      return Null_Optional_Tree;
   end Item_Of;

   function Find
     (Name : Optional_Tree; From : Region_Ptr; Num_Actuals : Natural)
      return Sym_Ptr
   is
      Next, Result : Sym_Ptr;
   begin
      if Is_Null (Name) or else Tree_Ptr_Of (Name).all not in
        Identifier.Tree | Selection.Tree | Qualified_Name.Tree
      then
         return null;
      end if;
      Next := Strict_Ada.Name_Symbol (Name, From);
      while Next /= null loop
         if Next.Kind = Operation_Sym_Kind
           and then Next.Enclosing_Region /= null
           and then Not_Null (Next.Definition)
           and then Tree_Ptr_Of (Next.Definition).all in Operation.Tree
         then
            declare
               Op : Operation.Tree renames
                 Operation.Tree (Tree_Ptr_Of (Next.Definition).all);
            begin
               if Op.Is_Expression_Function
                 and then Lists.Length (Op.Operation_Inputs) >= Num_Actuals
                 and then Loop_Rules.Has_Aspect
                   (Op, Mark, Next.Enclosing_Region)
               then
                  if Result /= null then
                     return null;
                  end if;
                  Result := Next;
               end if;
            end;
         end if;
         Next := Next_Homonym_In_Region (Next);
      end loop;
      return Result;
   end Find;

   procedure Check_Expression
     (Expr : Optional_Tree; From : Region_Ptr; Message : String;
      Self : Sym_Ptr := null; Inputs : Lists.List := Lists.Empty_List) is
   --  Report names in Expr that certainly prevent it from being static.  If
   --  it is the expression of a static function, then Self is the function,
   --  and the parameters in Inputs can be used, RM 6.8 (3.2/5).

      function Is_Parameter (Name : Optional_Tree) return Boolean is
        (Tree_Ptr_Of (Name).all in Identifier.Tree
         and then
           (for some I in 1 .. Lists.Length (Inputs) =>
              Lower (Subtree_Image (Param_Decl.Tree (Tree_Ptr_Of
                (Lists.Nth_Element (Inputs, I)).all).Name)) =
                  Lower (Subtree_Image (Name))));

      function Last_Name (Name : Optional_Tree) return String is
        (if Tree_Ptr_Of (Name).all in Selection.Tree
         then Lower (Subtree_Image
           (Selection.Tree (Tree_Ptr_Of (Name).all).Selector))
         elsif Tree_Ptr_Of (Name).all in Qualified_Name.Tree
         then Lower (Subtree_Image
           (Qualified_Name.Tree (Tree_Ptr_Of (Name).all).Id))
         else Lower (Subtree_Image (Name)));

      function Starts_With (Str, Prefix : String) return Boolean is
        (Ada.Strings.Fixed.Head (Str, Prefix'Length) = Prefix);

      function Can_Be_Static (Sym : Sym_Ptr) return Boolean is
      --  Return True if an operation with this name can be static
         Next : Sym_Ptr := Sym;
      begin
         while Next /= null loop
            if Next.Kind /= Operation_Sym_Kind
              or else Next.Enclosing_Region = null
              or else not Is_Strict_Ada_Region (Next.Enclosing_Region)
              or else Is_Null (Next.Definition)
              or else Tree_Ptr_Of (Next.Definition).all not in Operation.Tree
              or else Loop_Rules.Has_Aspect
                (Operation.Tree (Tree_Ptr_Of (Next.Definition).all), Mark,
                 Next.Enclosing_Region)
              or else Starts_With (Sym_Name (Next), "#")
              or else Starts_With (Sym_Name (Next), """")
              or else Starts_With (Lower (Sym_Name (Next)), "shift_")
              or else Starts_With (Lower (Sym_Name (Next)), "rotate_")
            then
               return True;
            end if;
            declare
               Def : Operation.Tree renames
                 Operation.Tree (Tree_Ptr_Of (Next.Definition).all);
            begin
               if Def.Is_Expression_Function
                 and then Lists.Is_Empty (Def.Operation_Inputs)
                 and then Starts_With
                   (Subtree_Image
                      (Invocation.Remove_Parentheses (Def.Statements)), "#")
               then
                  return True;  --  An enumeration literal
               end if;
            end;
            Next := Next_Homonym_In_Region (Next);
         end loop;
         return False;
      end Can_Be_Static;

      function Check (OT : Optional_Tree) return Boolean is
      --  Return False if something was reported
         Sym : Sym_Ptr;
      begin
         if Is_Null (OT) then
            return True;
         end if;
         declare
            T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
         begin
            if T in Identifier.Tree | Selection.Tree | Qualified_Name.Tree
            then
               if Is_Parameter (OT)
                 or else Last_Name (OT)'Length = 0
                 or else Last_Name (OT) (1) not in 'a' .. 'z'
               then
                  return True;
               end if;
               Sym := Strict_Ada.Name_Symbol (OT, From);
               if Sym = null then
                  return True;
               elsif Sym.Kind = Operation_Sym_Kind and then Sym = Self
                 and then Next_Homonym_In_Region (Sym) = null
               then
                  Sem_Error
                    (OT, "A static expression function cannot call itself "
                     & "(RM 6.8(5.4/5))");
                  return False;
               elsif (Sym.Kind = Operation_Sym_Kind
                      and then not Can_Be_Static (Sym))
                 or else Sym.Kind = Param_Sym_Kind
                 or else
                   (Sym.Kind = Object_Sym_Kind
                    and then Not_Null (Sym.Definition)
                    and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
                    and then Strict_Ada.Depends_On_Variable (OT, From))
               then
                  Sem_Error (OT, Message);
                  return False;
               end if;
               return True;
            elsif T in Property.Tree then
               return True;  --  A'Length can be static if A is not
            elsif T in Reference.Tree then
               return Check (Reference.Tree (T).Referent);
            end if;
            return
              (for all I in 1 .. Num_Operands (T) =>
                 Check (Nth_Operand (T, I)));
         end;
      end Check;

      Ignore : Boolean;
   begin
      Ignore := Check (Expr);
   end Check_Expression;

   function Is_Static_Subtype
     (Mark : Optional_Tree; From : Region_Ptr) return Boolean is
   --  Return False if Mark certainly denotes a subtype that is not static
      Sym : constant Sym_Ptr := Strict_Ada.Type_Symbol (Mark, From);
   begin
      return Sym = null
        or else
          (if Strict_Ada.Is_Scalar (Sym)
           then not Strict_Ada.Has_Variable_Bounds (Sym)
           else not Strict_Ada.Is_Record (Sym));
   end Is_Static_Subtype;

   procedure Check_Declaration
     (Op_Sem : Operation_Sem_Ptr; From : Region_Ptr)
   is
      Op : Operation.Tree renames
        Operation.Tree (Tree_Ptr_Of (Op_Sem.Definition).all);
      Item : constant Optional_Tree := Item_Of (Op, Mark);
      Known : Boolean;

      procedure Report (Problem : String) is
      begin
         Sem_Error (Item, "A static function " & Problem);
      end Report;
   begin
      if Is_Null (Item) then
         return;
      elsif not Loop_Rules.Static_Boolean
        (Reference.Tree (Tree_Ptr_Of (Item).all).Referent, From, Known)
      then
         if not Known then
            Sem_Error
              (Item, "The value of Static must be static (RM 6.8(3.6/5))");
         end if;
         return;
      elsif not Op.Is_Expression_Function then
         Report ("must be an expression function that is not a completion "
                 & "(RM 6.8(5.1/5))");
         return;
      end if;
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         declare
            Param : Param_Decl.Tree renames Param_Decl.Tree (Tree_Ptr_Of
              (Lists.Nth_Element (Op.Operation_Inputs, I)).all);
         begin
            if Param_Decl.Param_Is_Var (Param.Kind) then
               Report ("can only have parameters of mode ""in"" "
                       & "(RM 6.8(5.5/5))");
               return;
            elsif not Is_Static_Subtype (Param.Param_Type, From) then
               Report ("can only have parameters of static subtypes "
                       & "(RM 6.8(5.5/5))");
               return;
            end if;
         end;
      end loop;
      if Lists.Length (Op.Operation_Outputs) = 1
        and then not Is_Static_Subtype
          (Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
             (Op.Operation_Outputs, 1)).all).Param_Type, From)
      then
         Report ("must have a result of a static subtype (RM 6.8(5.6/5))");
         return;
      end if;
      if Not_Null (Item_Of (Op, "pre")) or else Not_Null (Item_Of (Op, "post"))
        or else Not_Null (Op.Preconditions)
        or else Not_Null (Op.Postconditions)
      then
         Report ("cannot have a precondition or postcondition "
                 & "(RM 6.8(5.7/5))");
      end if;
      Check_Expression
        (Op.Statements, From,
         "The expression of a static expression function must be potentially "
         & "static (RM 6.8(5.3/5))",
         Self => Strict_Ada.Name_Symbol (Op.Name, From),
         Inputs => Op.Operation_Inputs);
   end Check_Declaration;

   procedure Check_Number (Value : Optional_Tree; From : Region_Ptr) is
   begin
      Check_Expression
        (Value, From, "The value of a named number must be static "
         & "(RM 3.3.2(3))");
   end Check_Number;

   procedure Check_Completion (Op_Sem : Operation_Sem_Ptr) is
      Item : constant Optional_Tree := Item_Of
        (Operation.Tree (Tree_Ptr_Of (Op_Sem.Definition).all), Mark);
   begin
      if Not_Null (Item) then
         Sem_Error
           (Item, "Static can only be specified for an expression function "
            & "that is not a completion (RM 6.8(5.2/5))");
      end if;
   end Check_Completion;

end PSC.Trees.Semantics.Static_Functions;
