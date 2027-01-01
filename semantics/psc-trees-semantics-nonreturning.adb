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

with PSC.Ada_Issues;
with PSC.Source_Positions;
with PSC.Strings;
with PSC.Trees.Conditional;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Lists;
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Semantics.Loop_Rules;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Nonreturning is

   use PSC.Symbols;
   use type Source_Positions.Source_Position;

   Mark : constant String := "no_return";

   function Lower (Str : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Op_Tree (Op_Sem : Operation_Sem_Ptr) return Tree_Ptr is
     (Tree_Ptr_Of (Op_Sem.Definition));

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

   function Value_Of (Item : Optional_Tree) return Optional_Tree is
     (Reference.Tree (Tree_Ptr_Of (Item).all).Referent);

   function Is_Nonreturning (Op_Sem : Operation_Sem_Ptr) return Boolean is
     (Loop_Rules.Has_Aspect (Op_Sem, Mark));

   function Is_Dispatching (Op : Operation.Tree; From : Region_Ptr)
     return Boolean is
   --  Return True if a parameter is of a tagged type that is declared in the
   --  same region
   begin
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         if Tree_Ptr_Of (Lists.Nth_Element (Op.Operation_Inputs, I)).all in
           Param_Decl.Tree
         then
            declare
               Sym : constant Sym_Ptr := Strict_Ada.Type_Symbol
                 (Param_Decl.Tree (Tree_Ptr_Of (Lists.Nth_Element
                    (Op.Operation_Inputs, I)).all).Param_Type, From);
            begin
               if Sym /= null and then Strict_Ada.Is_Tagged (Sym) then
                  return True;
               end if;
            end;
         end if;
      end loop;
      return False;
   end Is_Dispatching;

   function Without_Parentheses (OT : Optional_Tree) return Optional_Tree is
     (if Not_Null (OT) and then Tree_Ptr_Of (OT).all in Invocation.Tree
        and then Is_Null (Invocation.Tree (Tree_Ptr_Of (OT).all).Prefix)
        and then Lists.Length
          (Invocation.Tree (Tree_Ptr_Of (OT).all).Operands) = 1
      then Without_Parentheses (Lists.Nth_Element
        (Invocation.Tree (Tree_Ptr_Of (OT).all).Operands, 1))
      else OT);

   function Is_Raise (OT : Optional_Tree) return Boolean is
     (Tree_Ptr_Of (OT).all in Conditional.Tree
      and then Subtree_Image
        (Conditional.Tree (Tree_Ptr_Of (OT).all).Then_Part) = "null"
      and then Subtree_Image
        (Conditional.Tree (Tree_Ptr_Of (OT).all).Else_Part) = "null"
      and then Ada.Strings.Fixed.Index
        (Subtree_Image (Conditional.Tree (Tree_Ptr_Of (OT).all).Cond),
         "Raise_Value") > 0);

   function Has_Call
     (OT : Optional_Tree; Pos : Source_Positions.Source_Position;
      Depth : Natural := 0) return Boolean is
   --  Return True if the call at Pos is in OT, and is nonreturning.  There
   --  can be checks of the result around it.
      Resolved : constant Optional_Tree :=
        (if Is_Null (OT) then OT else Resolved_Tree (OT));
      Sem : Sem_Ptr;
   begin
      if Is_Null (Resolved) or else Depth > 20 then
         return False;
      end if;
      Sem := Underlying_Sem_Info (Resolved);
      if Sem /= null and then Sem.all in Call_Semantic_Info'Class
        and then Find_Source_Pos (Resolved) = Pos
        and then Call_Sem_Ptr (Sem).Op_Sem /= null
        and then Is_Nonreturning (Call_Sem_Ptr (Sem).Op_Sem)
      then
         return True;
      end if;
      for I in 1 .. Num_Operands (Tree_Ptr_Of (Resolved).all) loop
         if Has_Call
           (Nth_Operand (Tree_Ptr_Of (Resolved).all, I), Pos, Depth + 1)
         then
            return True;
         end if;
      end loop;
      return False;
   end Has_Call;

   procedure Check_Declaration
     (Op_Sem : Operation_Sem_Ptr; From : Region_Ptr)
   is
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Op_Sem).all);
      Item : constant Optional_Tree := Item_Of (Op, Mark);
      Confirming : constant Optional_Tree := Item_Of (Op, Instance_Mark);
      Known, Value : Boolean := False;
      Is_Reported : Boolean := False;

      procedure Check_Overridden (Old : Sym_Ptr) is
         Old_Op : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Old.Definition).all);
      begin
         if not Is_Reported
           and then Loop_Rules.Has_Aspect (Old_Op, Mark, Old.Enclosing_Region)
           and then Is_Dispatching (Old_Op, Old.Enclosing_Region)
         then
            Is_Reported := True;
            Sem_Error
              (Op, "This overrides a nonreturning subprogram, so No_Return "
               & "must be True here");
         end if;
      end Check_Overridden;
   begin
      if Not_Null (Item) then
         Value := Loop_Rules.Static_Boolean (Value_Of (Item), From, Known);
         if not Known then
            Sem_Error (Item, "The value of No_Return must be static");
            return;
         end if;
      end if;
      if Not_Null (Confirming)
        and then
          (Loop_Rules.Static_Boolean (Value_Of (Confirming), From, Known)
             /= Value
           or else not Known)
      then
         Sem_Error
           (Confirming, "No_Return of an instance must have the same value as "
            & "for the generic subprogram");
      end if;
      if not Value and then Op_Sem.Associated_Symbol /= null then
         Strict_Ada.Visit_Overridden
           (Op_Sem.Associated_Symbol, Check_Overridden'Access);
      end if;
   end Check_Declaration;

   procedure Check_Body (Op_Sem : Operation_Sem_Ptr) is
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Op_Sem).all);
   begin
      if Not_Null (Item_Of (Op, Null_Mark)) and then Is_Nonreturning (Op_Sem)
      then
         Sem_Error (Op, "A null procedure cannot be nonreturning");
      elsif Op_Sem.Spec_Sem /= null and then Not_Null (Item_Of (Op, Mark))
      then
         Sem_Error
           (Item_Of (Op, Mark), "No_Return can only be specified for the "
            & "declaration of the subprogram, not for its body");
      end if;
   end Check_Body;

   Must_Be : constant String := "The renamed subprogram must be nonreturning, "
     & "since this completes the declaration of a nonreturning one";

   procedure Check_Renaming_As_Body (Op_Sem : Operation_Sem_Ptr) is
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Op_Sem).all);
   begin
      if Is_Nonreturning (Op_Sem)
        and then not Has_Call (Op.Statements, Find_Source_Pos (Op.Statements))
      then
         Sem_Error (Op, Must_Be);
      end if;
   end Check_Renaming_As_Body;

   procedure Check_Renaming (Op_Sem : Operation_Sem_Ptr) is
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Op_Sem).all);
      Item : constant Optional_Tree := Item_Of (Op, Mark);
      Known, Value : Boolean := False;
      From : constant Region_Ptr :=
        (if Op_Sem.Associated_Symbol = null then null
         else Op_Sem.Associated_Symbol.Enclosing_Region);
   begin
      if Not_Null (Item) and then From /= null then
         Value := Loop_Rules.Static_Boolean (Value_Of (Item), From, Known);
         if not Known then
            Sem_Error (Item, "The value of No_Return must be static");
         elsif Op.Is_Formal then
            if Value then
               Ada_Issues.Log_Use ("AI22-0090-1", Find_Source_Pos (Item));
               if not Is_Nonreturning (Op_Sem.Equiv_To) then
                  Sem_Error
                    (Op.Op_Equiv, "The actual subprogram for "
                     & Strings.To_String (Op_Sem.Associated_Symbol.Str)
                     & " must be nonreturning, since the formal one is");
               end if;
            end if;
         end if;
      end if;
   end Check_Renaming;

   procedure Check_Return
     (Stmt : Optional_Tree; Value, Resolved : Optional_Tree;
      Op_Sem : Operation_Sem_Ptr; Is_Extended : Boolean)
   is
      Pos : Source_Positions.Source_Position;

      Expr : constant Optional_Tree := Without_Parentheses (Value);
   begin
      if Op_Sem = null or else not Is_Nonreturning (Op_Sem) then
         return;
      elsif Is_Extended then
         Sem_Error
           (Stmt, "A nonreturning function cannot have an extended return "
            & "statement");
      elsif Is_Null (Expr) then
         Sem_Error
           (Stmt, "A nonreturning procedure cannot have a return statement");
      elsif Is_Raise (Expr) then
         return;
      else
         Pos := Find_Source_Pos (Expr);
         if Tree_Ptr_Of (Expr).all not in Invocation.Tree | Identifier.Tree
             | Qualified_Name.Tree | Selection.Tree
           or else not
             (Has_Call (Resolved, Pos)
              or else (Tree_Ptr_Of (Expr).all in Selection.Tree
                       and then Has_Call
                         (Resolved, Find_Source_Pos
                            (Selection.Tree
                               (Tree_Ptr_Of (Expr).all).Selector))))
         then
            Sem_Error
              (Expr,
               (if Operation.Tree (Op_Tree (Op_Sem).all).Is_Renaming_As_Body
                then Must_Be
                else "A nonreturning function can only return a raise "
                  & "expression or the call of a nonreturning function"));
         end if;
      end if;
   end Check_Return;

end PSC.Trees.Semantics.Nonreturning;
