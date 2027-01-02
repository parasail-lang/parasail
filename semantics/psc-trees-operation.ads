------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2021, AdaCore                     --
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
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

with PSC.Trees.Lists;
package PSC.Trees.Operation is
   --  Representation for a function, procedure, or operator

   use Lists;

   type Operation_Kind_Enum is (
     Function_Operation,
     Procedure_Operation,
     Func_Operation,
     Proc_Operation,
     Operator_Operation,
     Op_Operation,
     Lambda_Operation,
     Func_Type_Specifier,
     Proc_Type_Specifier,
     Protected_Func_Type,
     Protected_Proc_Type);

   subtype Operation_Specifier is Operation_Kind_Enum
     range Function_Operation .. Op_Operation;

   subtype Func_Proc_Specifier is Operation_Kind_Enum
     range Function_Operation .. Proc_Operation;

   subtype Operation_Type_Specifier is Operation_Kind_Enum
     range Func_Type_Specifier .. Protected_Proc_Type;

   type Loop_Body_Enum is
     (Not_A_Loop_Body, Loop_Call, Unresolved_Loop_Body, Loop_Body);
   --  Loop_Body is a lambda expression with the statements of a loop that has
   --  a procedural iterator (see Make_Procedural_Loop in the parser for
   --  strict Ada).  It is unresolved until the types of its parameters are
   --  known; then it is copied.  Loop_Call is a local procedure that contains
   --  just the call of the iterating procedure.
   --  A return statement inside of these is for an enclosing operation.

   Max_Implementations : constant := 3;
   --  See Implementation below

   type Indicator_Enum is (Unspecified, Overriding_Op, Not_Overriding_Op);
   --  The overriding indicator of a subprogram or entry of strict Ada

   type Tree is new Trees.Tree with record
      Name : Optional_Tree; --  Qualified or Identifier
      Loop_Part : Loop_Body_Enum := Not_A_Loop_Body;
      Loop_Is_Parallel : Boolean := False;
      Loop_Has_Parentheses : Boolean := False;
      --  True if the name of the iterating procedure is not just a name
      Loop_Leaves : List;
      --  For a loop body, the statements that leave the loop.  These are used
      --  only for error messages, and are not operands.
      Operation_Kind : Operation_Kind_Enum := Function_Operation;
      Import_Clauses : List;
      Use_Clauses : List;
      --  In strict Ada, the use clauses in the context clause of the subunit,
      --  if this is in the body of a protected unit.  They are not operands.
      Operation_Inputs : List;
      Operation_Outputs : List;
      Global_Read_List : List;
      Global_Update_List : List;
      Preconditions : Optional_Tree;
      Postconditions : Optional_Tree;
      Is_Abstract : Boolean := False;
      Is_Optional : Boolean := False;
      Is_Queued : Boolean := False;
      Is_Def : Boolean := False;
      Is_Expression_Function : Boolean := False;
      Has_Invariant_Checks : Boolean := False;
      --  True if PSC.Trees.Semantics.Strict_Ada.Boundary_Test has given a test
      Entry_Check : Optional_Tree := Null_Optional_Tree;
      --  In strict Ada, an annotation that is evaluated before the
      --  preconditions.  It raises Constraint_Error if an actual parameter is
      --  constrained, but its formal parameter must not be.
      Has_Class_Contracts : Boolean := False;
      --  True if the class-wide preconditions and postconditions that apply
      --  to the operation have been added
      Post_Is_Ignored, Class_Post_Is_Ignored : Boolean := False;
      --  True if the assertion policy for Post or Post'Class is Ignore at
      --  the declaration, in strict Ada
      Is_Inherited : Boolean := False;
      --  True for an operation that only calls the one that is inherited from
      --  the parent type, see Stable_Properties.Inherited_Operations
      Has_Stable_Properties : Boolean := False;
      --  True if the aspect Stable_Properties has been checked, and the
      --  postconditions for it have been added
      Is_Renaming_As_Body : Boolean := False;
      --  True if this is a renaming that has been changed to a body that
      --  calls the other subprogram
      Has_Exit_Mark : Boolean := False;
      --  True once the postcondition is complete, with At_Exit if necessary
      Is_Import : Boolean := False;
      Is_Entry : Boolean := False;
      --  True for the operation that calls an entry of strict Ada
      Indicator : Indicator_Enum := Unspecified;
      Implementation : Natural := 0;
      --  Not 0 for a primitive subprogram that stands for an entry or a
      --  protected operation of a type with progenitors, until the first
      --  pass.  These are numbered, since one entry can implement subprograms
      --  that differ in their first parameter.
      Is_Implementation : Boolean := False;
      --  True for such a subprogram, after the first pass
      Companion_Param : Natural := 0;
      --  Not 0 for the companion of a subprogram with an access parameter,
      --  until the first pass.  It has the designated object instead.  This
      --  is the index of a parameter that was changed.
      Accepted_Entry : Optional_Tree;
      --  For the body of an accept statement, the name of the operation that
      --  calls the entry; this is not an operand
      Aspects : List;
      --  The aspects of a subprogram or entry of strict Ada that are used by
      --  the semantic phase, each a Reference.  These are not operands.
      Is_Formal : Boolean := False;
      Is_Generic_Formal : Boolean := False;
      --  True for a formal subprogram of a generic unit of strict Ada, also
      --  in the sample instance, where Is_Formal is False.
      --  True for the declaration, in an instance, of a formal subprogram,
      --  which is not visible outside the instance
      Has_Contract : Boolean := False;
      --  True for a formal subprogram, or the subprogram that stands for an
      --  access-to-subprogram type, with the aspect Pre or Post in strict Ada
      Is_Protected_Access : Boolean := False;
      --  True for the lambda expression that stands for the attribute Access
      --  of a protected subprogram in strict Ada
      Is_Independent : Boolean := False;
      --  True for a lambda expression that does not refer to the frame of the
      --  subprogram around it.  Its value can be used after that has returned.
      Op_Equiv : Optional_Tree;
      Op_Location : Optional_Tree;
      Import_Info : List;
      Dequeue_Condition : Optional_Tree;
      Statements : Optional_Tree;
   end record;

   function Make
     (Name : Optional_Tree;
      Operation_Kind : Operation_Kind_Enum;
      Operation_Inputs : List;
      Operation_Outputs : List;
      Global_Read_List : List := Lists.Empty_List;
      Global_Update_List : List := Lists.Empty_List;
      Preconditions : Optional_Tree;
      Postconditions : Optional_Tree;
      Is_Abstract : Boolean := False;
      Is_Optional : Boolean := False;
      Is_Queued : Boolean := False;
      Is_Def : Boolean := False;
      Is_Expression_Function : Boolean := False;
      Is_Import : Boolean := False;
      Dequeue_Condition : Optional_Tree := Null_Optional_Tree;
      Statements : Optional_Tree := Null_Optional_Tree)
      return Optional_Tree;
   --  Build up an operation

   function Add_Op_Default
     (Op_Decl : Optional_Tree;
      Op_Default : Optional_Tree)
      return Optional_Tree;
   --  Add "Default" to an operation
   --  Requires: Op_Decl must be a tree of type
   --  Operation.Tree with Is_Def False.

   function Add_Op_Equiv
     (Op_Decl : Optional_Tree;
      Op_Equiv : Optional_Tree)
      return Optional_Tree;
   --  Add "Op_Equiv" to an operation
   --  Requires: Op_Decl must be a tree of type
   --  Operation.Tree with Is_Def False.

   function Add_Op_Location
     (Op_Decl : Optional_Tree;
      Op_Location : Optional_Tree)
      return Optional_Tree;
   --  Add "Op_Location" to an operation
   --  Requires: Op_Decl must be a tree of type
   --  Operation.Tree with Is_Def False, or with Op_Equiv specified.

   function Add_Import_Info
     (Op_Decl : Optional_Tree;
      Import_Info : List)
      return Optional_Tree;
   --  Add import info to an operation declaration.
   --  Requires: Op_Decl must be a tree of type
   --  Operation.Tree with Is_Def False.

   function Num_Operands (T : Tree) return Natural;
   --  Return number of operands of given Tree

   function Nth_Operand (T : Tree; N : Positive) return Optional_Tree;
   --  Return Nth operand of given Tree

   procedure Set_Nth_Operand
     (T : in out Tree;
      N : Positive;
      New_Operand : Optional_Tree);
   --  Set Nth operand of given Tree

   function Kind (T : Tree) return Tree_Kind_Enum is (Operation_Kind);
   -- Return tree type as enum

   function Substitute_Operands
     (T : Tree;
      New_Operands : Tree_Array)
      return Optional_Tree;
   --  Create a new tree given new operands and an existing tree.
   --  The default implementation dispatches to Set_Nth_Operand but
   --  it may be overridden for efficiency.
   --  Requires: New_Operands'Length = Num_Operands(T)

   procedure Display_Subtree
     (T : Tree;
      On : access Ada.Streams.Root_Stream_Type'Class;
      Indent : Natural := 0;
      Use_Short_Form : Boolean := False);
   --  Produce a human readable display of a subtree, at the given indent
   --  If Use_Short_Form is True, then elide some of the output for
   --  a module or an operation.

   procedure Visit (T : Tree; Visitor : in out Root_RO_Tree_Visitor'Class);
   --  Call appropriate RO *_Action procedure on Visitor

   procedure Visit
     (T : in out Tree;
      Visitor : in out Root_RW_Tree_Visitor'Class);
   --  Call appropriate RW *_Action procedure on Visitor

   function Find_Source_Pos
     (T : Tree)
      return Source_Positions.Source_Position;
   --  Walk into tree to try to find a meaningful source position

end PSC.Trees.Operation;
