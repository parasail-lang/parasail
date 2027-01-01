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

with PSC.Strings;
with PSC.Trees.Binary;
with PSC.Trees.Identifier;
with PSC.Trees.Invocation;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Operation;
with PSC.Trees.Param_Decl;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Qualifier;
with PSC.Trees.Reference;
with PSC.Trees.Selection;
with PSC.Trees.Unary;
with PSC.Trees.Semantics.Strict_Ada;
package body PSC.Trees.Semantics.Loop_Rules is

   use PSC.Symbols;
   use PSC.Trees.Semantics.Info;
   use type Binary.Binary_Operator_Enum;
   use type Operation.Loop_Body_Enum;
   use type Operation.Operation_Kind_Enum;
   use type Param_Decl.Param_Kind;

   function Lower (Str : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Op_Tree (Op_Sem : Operation_Sem_Ptr) return Tree_Ptr is
     (Tree_Ptr_Of (Op_Sem.Definition));

   function Is_Id (OT : Optional_Tree) return Boolean is
     (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Identifier.Tree);

   function Image (Id : Optional_Tree) return String is
     (if Is_Id (Id)
      then Strings.To_String (Identifier.Tree (Tree_Ptr_Of (Id).all).Str)
      else "");

   function Static_Boolean
     (OT : Optional_Tree; From : Region_Ptr; Known : out Boolean)
      return Boolean
   is
      Left, Right : Boolean;
      Sym : Sym_Ptr;
   begin
      Known := False;
      if Is_Null (OT) then
         return False;
      end if;
      declare
         T : Trees.Tree'Class renames Tree_Ptr_Of (OT).all;
      begin
         if T in Identifier.Tree
           and then Lower (Image (OT)) in "#true" | "#false"
         then
            Known := True;
            return Lower (Image (OT)) = "#true";
         elsif T in Identifier.Tree | Selection.Tree then
            Sym := Strict_Ada.Name_Symbol (OT, From);
            if Lower (Subtree_Image (OT)) in
                "true" | "false" | "standard.true" | "standard.false"
              and then
                (Sym = null
                 or else not Is_Strict_Ada_Region (Sym.Enclosing_Region))
            then
               --  Those of Standard
               Known := True;
               return Lower (Subtree_Image (OT)) in "true" | "standard.true";
            elsif Sym = null then
               return False;
            elsif Not_Null (Sym.Definition)
              and then Tree_Ptr_Of (Sym.Definition).all in Obj_Decl.Tree
              and then Obj_Decl.Tree
                (Tree_Ptr_Of (Sym.Definition).all).Is_Const
              and then Sym.Enclosing_Region /= null
            then
               return Static_Boolean
                 (Obj_Decl.Tree (Tree_Ptr_Of (Sym.Definition).all).Obj_Value,
                  Sym.Enclosing_Region, Known);
            end if;
         elsif T in Unary.Tree
           and then Unary."=" (Unary.Tree (T).Operator, Unary.Not_Op)
         then
            return not Static_Boolean (Unary.Tree (T).Operand, From, Known);
         elsif T in Binary.Tree
           and then Binary.Tree (T).Operator in Binary.And_Op | Binary.Or_Op
             | Binary.Xor_Op | Binary.And_Then_Op | Binary.Or_Else_Op
         then
            Left := Static_Boolean (Binary.Tree (T).Left_Operand, From, Known);
            if Known then
               Right := Static_Boolean
                 (Binary.Tree (T).Right_Operand, From, Known);
            end if;
            return Known
              and then
                (case Binary.Tree (T).Operator is
                    when Binary.And_Op | Binary.And_Then_Op => Left and Right,
                    when Binary.Xor_Op => Left xor Right,
                    when others => Left or Right);
         elsif T in Binary.Tree
           and then Binary.Tree (T).Operator in Binary.Relational_Ops
         then
            declare
               Low, High : Long_Long_Integer;
            begin
               Strict_Ada.Get_Truth (OT, From, Left, Known);
               if Known then
                  return Left;
               end if;
               Strict_Ada.Evaluate
                 (Binary.Tree (T).Left_Operand, From, Low, Known);
               if Known then
                  Strict_Ada.Evaluate
                    (Binary.Tree (T).Right_Operand, From, High, Known);
               end if;
               if not Known then
                  return False;
               end if;
               case Binary.Tree (T).Operator is
                  when Binary.Less_Op    => return Low < High;
                  when Binary.LEQ_Op     => return Low <= High;
                  when Binary.Equal_Op   => return Low = High;
                  when Binary.NEQ_Op     => return Low /= High;
                  when Binary.GEQ_Op     => return Low >= High;
                  when Binary.Greater_Op => return Low > High;
                  when others            => Known := False;
               end case;
            end;
         elsif T in Invocation.Tree
           and then Lists.Length (Invocation.Tree (T).Operands) = 1
           and then Is_Null (Invocation.Tree (T).Prefix)
         then
            --  In parentheses
            return Static_Boolean
              (Lists.Nth_Element (Invocation.Tree (T).Operands, 1), From,
               Known);
         end if;
      end;
      Strict_Ada.Get_Truth (OT, From, Left, Known);
      return Left;
   end Static_Boolean;

   function Aspect_Item (Op : Operation.Tree; Mark : String)
     return Optional_Tree is
   --  Return "Mark => Value" from the aspects of Op, or a null tree
   begin
      for I in 1 .. Lists.Length (Op.Aspects) loop
         if Lower (Image (Reference.Tree (Tree_Ptr_Of
           (Lists.Nth_Element (Op.Aspects, I)).all).Key)) = Mark
         then
            return Lists.Nth_Element (Op.Aspects, I);
         end if;
      end loop;
      return Null_Optional_Tree;
   end Aspect_Item;

   function Has_Aspect
     (Op : Operation.Tree; Mark : String; From : Region_Ptr) return Boolean is
   --  Return True if the aspect is specified as True for Op
      Item : constant Optional_Tree := Aspect_Item (Op, Mark);
      Known : Boolean;
   begin
      return Not_Null (Item)
        and then Static_Boolean
          (Reference.Tree (Tree_Ptr_Of (Item).all).Referent, From, Known)
        and then Known;
   end Has_Aspect;

   function Has_Aspect (Op_Sem : Operation_Sem_Ptr; Mark : String)
     return Boolean is
   --  Look through renamings
      Next : Operation_Sem_Ptr := Op_Sem;
   begin
      for I in 1 .. 20 loop
         if Next /= null and then Next.Spec_Sem /= null then
            --  The aspects are those of the declaration, not of the body
            Next := Next.Spec_Sem;
         end if;
         exit when Next = null or else Is_Null (Next.Definition)
           or else Next.Target_Value /= Null_Optional_Tree
           or else Op_Tree (Next).all not in Operation.Tree;
         if Next.Associated_Symbol /= null
           and then Has_Aspect
             (Operation.Tree (Op_Tree (Next).all), Mark,
              Next.Associated_Symbol.Enclosing_Region)
         then
            return True;
         end if;
         Next := Next.Equiv_To;
      end loop;
      return False;
   end Has_Aspect;

   function Anonymous_Access (Param : Optional_Tree) return Optional_Tree is
   --  If the parameter is of an anonymous access-to-subprogram type, then
   --  return the tree of the type, else a null tree
   begin
      if Tree_Ptr_Of (Param).all in Param_Decl.Tree then
         declare
            Mark : constant Optional_Tree := Qualifier.Unqualified_Tree
              (Param_Decl.Tree (Tree_Ptr_Of (Param).all).Param_Type);
         begin
            if Not_Null (Mark) and then Tree_Ptr_Of (Mark).all in Operation.Tree
            then
               return Mark;
            end if;
         end;
      end if;
      return Null_Optional_Tree;
   end Anonymous_Access;

   function Num_Anonymous (Op : Operation.Tree) return Natural is
      Result : Natural := 0;
   begin
      for I in 1 .. Lists.Length (Op.Operation_Inputs) loop
         if Not_Null (Anonymous_Access
           (Lists.Nth_Element (Op.Operation_Inputs, I)))
         then
            Result := Result + 1;
         end if;
      end loop;
      return Result;
   end Num_Anonymous;

   procedure Check_Aspects
     (Op_Sem : Operation_Sem_Ptr; From : Region_Ptr)
   is
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Op_Sem).all);

      procedure Check_One (Mark, Name : String) is
         Item : constant Optional_Tree := Aspect_Item (Op, Mark);
         Known, Value : Boolean;
      begin
         if Is_Null (Item) then
            return;
         elsif Mark /= "parallel_calls" and then Num_Anonymous (Op) /= 1 then
            Sem_Error
              (Item, Name & " is only allowed for a subprogram or entry with "
               & "exactly one parameter of an anonymous access-to-subprogram "
               & "type");
            return;
         end if;
         Value := Static_Boolean
           (Reference.Tree (Tree_Ptr_Of (Item).all).Referent, From, Known);
         if not Known then
            Sem_Error (Item, "The value of " & Name & " must be static");
         elsif Value and then Op.Is_Entry and then Mark = "allows_exit" then
            Sem_Error (Item, "An entry cannot allow exit");
         end if;
      end Check_One;

      procedure Check_Overridden (Old : Sym_Ptr) is
      --  Old is overridden by Op
         Old_Op : Operation.Tree renames
           Operation.Tree (Tree_Ptr_Of (Old.Definition).all);

         procedure Check_Promise (Mark, Name : String) is
         begin
            if Has_Aspect (Old_Op, Mark, Old.Enclosing_Region)
              and then not Has_Aspect (Op, Mark, From)
            then
               Sem_Error
                 (Op, "This overrides a subprogram for which " & Name
                  & " is True, so it must be True here");
            end if;
         end Check_Promise;
      begin
         Check_Promise ("allows_exit", "Allows_Exit");
         Check_Promise ("parallel_iterator", "Parallel_Iterator");
      end Check_Overridden;
   begin
      Check_One ("allows_exit", "Allows_Exit");
      Check_One ("parallel_iterator", "Parallel_Iterator");
      Check_One ("parallel_calls", "Parallel_Calls");
      if Has_Aspect (Op, "allows_exit", From)
        and then Has_Aspect (Op, "parallel_iterator", From)
      then
         Sem_Error
           (Aspect_Item (Op, "parallel_iterator"),
            "Allows_Exit and Parallel_Iterator cannot both be True");
      end if;
      if Num_Anonymous (Op) = 1 and then Op_Sem.Associated_Symbol /= null then
         Strict_Ada.Visit_Overridden
           (Op_Sem.Associated_Symbol, Check_Overridden'Access);
      end if;
   end Check_Aspects;

   function Same_Type
     (Left, Right : Optional_Tree; Left_From, Right_From : Region_Ptr;
      Exactly : Boolean := False) return Boolean
   is
   --  Return False if the two names of types, or anonymous access types, are
   --  known to be different.  If Exactly, then the subtypes must be the same.
      L : constant Optional_Tree := Qualifier.Unqualified_Tree (Left);
      R : constant Optional_Tree := Qualifier.Unqualified_Tree (Right);

      function Base_Type (Sym : Sym_Ptr) return Type_Sem_Ptr is
        (if Sym.Sem_Info /= null
           and then Sym.Sem_Info.all in Type_Semantic_Info'Class
         then Type_Sem_Ptr (Sym.Sem_Info).U_Base_Type
         else null);

      function Is_Name (OT : Optional_Tree) return Boolean is
        (Tree_Ptr_Of (OT).all in Identifier.Tree | Selection.Tree);

      function Is_Access (OT : Optional_Tree) return Boolean is
      --  Return True for A2X.Core.Access_Values<T>.X, and so on
        (Tree_Ptr_Of (OT).all in Qualified_Name.Tree
         and then Not_Null
           (Qualified_Name.Tree (Tree_Ptr_Of (OT).all).Prefix)
         and then Tree_Ptr_Of
           (Qualified_Name.Tree (Tree_Ptr_Of (OT).all).Prefix).all in
             Invocation.Tree);

      function Instance (OT : Optional_Tree) return Tree_Ptr is
        (Tree_Ptr_Of (Qualified_Name.Tree (Tree_Ptr_Of (OT).all).Prefix));
   begin
      if Is_Null (L) or else Is_Null (R) then
         return True;
      elsif Is_Name (L) and then Is_Name (R) then
         declare
            Left_Sym : constant Sym_Ptr := Strict_Ada.Type_Symbol
              (L, Left_From);
            Right_Sym : constant Sym_Ptr := Strict_Ada.Type_Symbol
              (R, Right_From);
         begin
            return Left_Sym = null or else Right_Sym = null
              or else Left_Sym = Right_Sym
              or else
                (not Exactly
                 and then
                   (Strict_Ada.Declared_Type (Left_Sym) =
                      Strict_Ada.Declared_Type (Right_Sym)
                    or else
                      (Base_Type (Left_Sym) /= null
                       and then Base_Type (Left_Sym) =
                         Base_Type (Right_Sym))));
         end;
      elsif Is_Access (L) and then Is_Access (R) then
         declare
            Left_Inst : Invocation.Tree renames
              Invocation.Tree (Instance (L).all);
            Right_Inst : Invocation.Tree renames
              Invocation.Tree (Instance (R).all);
         begin
            return Subtree_Image (Left_Inst.Prefix) =
                Subtree_Image (Right_Inst.Prefix)
              and then Lists.Length (Left_Inst.Operands) =
                Lists.Length (Right_Inst.Operands)
              and then
                (for all I in 1 .. Lists.Length (Left_Inst.Operands) =>
                   Same_Type
                     (Lists.Nth_Element (Left_Inst.Operands, I),
                      Lists.Nth_Element (Right_Inst.Operands, I),
                      Left_From, Right_From, Exactly => True));
         end;
      else
         return not (Is_Access (L) or else Is_Access (R));
      end if;
   end Same_Type;

   procedure Check_Loop
     (Call : Optional_Tree; Callee : Operation_Sem_Ptr;
      Loop_Body : Operation.Tree; Formal : Optional_Tree;
      Is_Dispatching : Boolean; From : Region_Ptr)
   is
   --  Loop_Body is the lambda expression before it was resolved, and Formal
   --  is the parameter that it is passed for
      Op : Operation.Tree renames Operation.Tree (Op_Tree (Callee).all);
      Is_Object : constant Boolean := Not_Null (Callee.Target_Value);
      Access_Type : constant Optional_Tree :=
        (if Is_Null (Formal) then Null_Optional_Tree
         else Anonymous_Access (Formal));
      Is_Parallel : constant Boolean := not Is_Object
        and then Has_Aspect (Callee, "parallel_iterator");
   begin
      if Op.Is_Entry then
         Sem_Error
           (Call, "A procedural iterator cannot name an entry; rename it as a "
            & "procedure");
         return;
      elsif not Lists.Is_Empty (Op.Operation_Outputs) then
         Sem_Error (Call, "A procedural iterator must name a procedure");
         return;
      elsif Is_Object and then not Loop_Body.Loop_Has_Parentheses then
         Sem_Error
           (Call, "The name of an access object needs ""(<>)"" here, or "
            & """."" and ""all""");
         return;
      elsif Is_Null (Access_Type)
        or else Operation.Tree
          (Tree_Ptr_Of (Access_Type).all).Operation_Kind not in
            Operation.Proc_Type_Specifier | Operation.Protected_Proc_Type
      then
         Sem_Error
           (Call, "The parameter for the loop body must be of an anonymous "
            & "access-to-procedure type");
         return;
      elsif Callee.Is_Abstract and then not Is_Dispatching then
         Sem_Error
           (Call, "An abstract procedure can only be called by dispatching");
      end if;

      declare
         Expected : Lists.List renames Operation.Tree
           (Tree_Ptr_Of (Access_Type).all).Operation_Inputs;
         Region : constant Region_Ptr :=
           (if Callee.Nested_Region /= null then Callee.Nested_Region
            else From);
      begin
         for I in 1 .. Integer'Min
           (Lists.Length (Expected), Lists.Length (Loop_Body.Operation_Inputs))
         loop
            declare
               Written_Param : constant Optional_Tree :=
                 Lists.Nth_Element (Loop_Body.Operation_Inputs, I);
               Written : Param_Decl.Tree renames
                 Param_Decl.Tree (Tree_Ptr_Of (Written_Param).all);
               Profile : Param_Decl.Tree renames Param_Decl.Tree
                 (Tree_Ptr_Of (Lists.Nth_Element (Expected, I)).all);
            begin
               if Not_Null (Written.Param_Type)
                 and then
                   (Written.Kind /= Profile.Kind
                    or else not Same_Type
                      (Written.Param_Type, Profile.Param_Type, From, Region))
               then
                  Sem_Error
                    (Written_Param, "The mode or type is not that of the "
                     & "parameter of the access-to-procedure type");
               end if;
            end;
         end loop;
      end;

      if Loop_Body.Loop_Is_Parallel and then not Is_Parallel then
         Sem_Error
           (Call, """parallel"" is only allowed for a procedure with "
            & "Parallel_Iterator => True");
      elsif Is_Parallel and then not Loop_Body.Loop_Is_Parallel then
         Sem_Error
           (Call, "The loop must be ""parallel"", since the procedure has "
            & "Parallel_Iterator => True");
      end if;
      if not Lists.Is_Empty (Loop_Body.Loop_Leaves)
        and then (Is_Object or else not Has_Aspect (Callee, "allows_exit"))
      then
         for I in 1 .. Lists.Length (Loop_Body.Loop_Leaves) loop
            Sem_Error
              (Lists.Nth_Element (Loop_Body.Loop_Leaves, I),
               "This statement leaves a loop whose procedure doesn't have "
               & "Allows_Exit => True");
         end loop;
      end if;
   end Check_Loop;

   procedure Check_Call (Call : Optional_Tree; From : Region_Ptr) is
      Call_Sem : Call_Sem_Ptr;
      Callee : Operation_Sem_Ptr;
      Num_Implicit : Natural := 0;
      Is_Dispatching : Boolean := False;
      Is_Parallel : Boolean;
      Inputs, Actuals : Lists.List;

      function Is_Call (OT : Optional_Tree) return Boolean is
        (Not_Null (OT) and then Tree_Ptr_Of (OT).all in Invocation.Tree);
   begin
      if not Is_Call (Call) or else Sem_Info (Call) = null
        or else Underlying_Sem_Info (Resolved_Tree (Call)) = null
        or else Underlying_Sem_Info (Resolved_Tree (Call)).all not in
          Call_Semantic_Info'Class
      then
         return;
      end if;
      Call_Sem := Call_Sem_Ptr (Underlying_Sem_Info (Resolved_Tree (Call)));
      Callee := Call_Sem.Op_Sem;
      if Callee = null or else Is_Null (Callee.Definition)
        or else Op_Tree (Callee).all not in Operation.Tree
      then
         return;
      end if;
      Inputs := Operation.Tree (Op_Tree (Callee).all).Operation_Inputs;
      Actuals := Invocation.Tree (Tree_Ptr_Of (Call).all).Operands;
      Is_Parallel := Has_Aspect (Callee, "parallel_iterator");

      if Is_Call (Sem_Ptr (Sem_Info (Call)).Definition) then
         --  In Obj.Op (X), Obj is the first parameter
         declare
            All_Actuals : Lists.List renames Invocation.Tree
              (Tree_Ptr_Of (Sem_Ptr (Sem_Info (Call)).Definition).all)
                .Operands;
         begin
            Num_Implicit := Integer'Max
              (0, Lists.Length (All_Actuals) - Lists.Length (Actuals));
            for I in 1 .. Lists.Length (All_Actuals) loop
               declare
                  Actual_Type : constant Type_Sem_Ptr :=
                    Resolved_Type (Lists.Nth_Element (All_Actuals, I));
               begin
                  if Actual_Type /= null and then Actual_Type.Is_Polymorphic
                  then
                     Is_Dispatching := True;
                  end if;
               end;
            end loop;
         end;
      end if;

      for I in 1 .. Lists.Length (Actuals) loop
         declare
            Actual : Optional_Tree := Lists.Nth_Element (Actuals, I);
            Formal : Optional_Tree := Null_Optional_Tree;
         begin
            if Tree_Ptr_Of (Actual).all in Reference.Tree then
               declare
                  Key : constant String :=
                    Image (Reference.Tree (Tree_Ptr_Of (Actual).all).Key);
               begin
                  for J in 1 .. Lists.Length (Inputs) loop
                     if Tree_Ptr_Of (Lists.Nth_Element (Inputs, J)).all in
                         Param_Decl.Tree
                       and then
                         (if Key = "<>last" then J = Lists.Length (Inputs)
                          else Lower (Image (Param_Decl.Tree (Tree_Ptr_Of
                            (Lists.Nth_Element (Inputs, J)).all).Name)) =
                              Lower (Key))
                     then
                        Formal := Lists.Nth_Element (Inputs, J);
                     end if;
                  end loop;
               end;
               Actual := Reference.Tree (Tree_Ptr_Of (Actual).all).Referent;
            elsif I + Num_Implicit <= Lists.Length (Inputs) then
               Formal := Lists.Nth_Element (Inputs, I + Num_Implicit);
            end if;

            if Not_Null (Actual)
              and then Tree_Ptr_Of (Actual).all in Operation.Tree
              and then Operation.Tree (Tree_Ptr_Of (Actual).all).Loop_Part /=
                Operation.Not_A_Loop_Body
            then
               Check_Loop
                 (Call, Callee, Operation.Tree (Tree_Ptr_Of (Actual).all),
                  Formal, Is_Dispatching, From);
            elsif Is_Parallel and then Not_Null (Formal)
              and then Not_Null (Anonymous_Access (Formal))
            then
               declare
                  Name : Optional_Tree := Actual;
                  Sym : Sym_Ptr;
               begin
                  --  The parser makes "access_to" (P) of P'Access
                  if Is_Call (Name)
                    and then Lists.Length (Invocation.Tree
                      (Tree_Ptr_Of (Name).all).Operands) = 1
                    and then Image (Invocation.Tree
                      (Tree_Ptr_Of (Name).all).Prefix) = """access_to"""
                  then
                     Name := Lists.Nth_Element
                       (Invocation.Tree (Tree_Ptr_Of (Name).all).Operands, 1);
                  end if;
                  Sym := Strict_Ada.Name_Symbol (Name, From);
                  if Sym /= null and then Sym.Kind = Operation_Sym_Kind
                    and then Next_Homonym_In_Region (Sym) = null
                    and then Sym.Sem_Info /= null
                    and then Sym.Sem_Info.all in Operation_Semantic_Info
                    and then not Has_Aspect
                      (Operation_Sem_Ptr (Sym.Sem_Info), "parallel_calls")
                  then
                     Sem_Error
                       (Call, "Parallel_Calls must be True for "
                        & Sym_Name (Sym)
                        & ", which might be called in parallel");
                  end if;
               end;
            end if;
         end;
      end loop;
   end Check_Call;

end PSC.Trees.Semantics.Loop_Rules;
