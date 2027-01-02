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
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE.                            --
--                                                                          --
-- As a special exception under Section 7 of GPL version 3, you are granted --
-- additional permissions described in the GCC Runtime Library Exception,   --
-- version 3.1, as published by the Free Software Foundation. See           --
-- documentation/COPYING3 and documentation/GCC_RUNTIME3_1 for details.     --
--                                                                          --
-- In particular,  you can freely  distribute your programs  built with     --
-- the ParaSail, Sparkel, Javallel, or Parython compiler, including any     --
-- required library run-time units written in Ada or in any of the above    --
-- languages, using any licensing terms  of your choosing.                  --
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

with PSC.Trees.Identifier;
with PSC.Trees.Qualified_Name;
with PSC.Trees.Lists;
package PSC.Trees.Obj_Decl is
   --  Representation for a declaration of an object

   use Lists;

   type Tree is new Trees.Tree with record
      Name : Identifier.Tree;
      Is_Var : Boolean := False;
      Is_Const : Boolean := False;
      Is_Ref : Boolean := False;
      Is_Optional : Boolean := False;
      Is_Move : Boolean := False;
      Is_Global : Boolean := False;
      In_Region : Optional_Tree;
      Obj_Type : Optional_Tree;
      Obj_Value : Optional_Tree;
      Presence : Optional_Tree;
      --  For a component of a variant in strict Ada, the condition on the
      --  discriminants under which the component exists.  This is never
      --  analyzed, so it is not one of the operands.
      Constraint : Optional_Tree;
      --  For a component of an array type with bounds that depend on the
      --  discriminants, T (...) with the index constraint.  This is never
      --  analyzed either.
      Partial_View : Optional_Tree;
      --  In strict Ada, the deferred constant that this one completes, or
      --  null.  It is not analyzed.
      Is_Renamed_Value : Boolean := False;
      --  True if a renaming of a value has been turned into a constant
      Is_Aliased : Boolean := False;
      --  True for an object or component of strict Ada that is aliased
      Starts_Empty : Boolean := False;
      --  True for a variable of strict Ada that is an unconstrained array
      --  and has no initial value; see PSC.Trees.Semantics.Unconstrained
      Constrained_Aspect : Optional_Tree;
      --  The value given for the aspect Constrained in strict Ada, or null.
      --  For a subtype it is that of the hidden constant T@Is_Constrained.
      --  It is not one of the operands.
      Is_Generic_Formal : Boolean := False;
      --  True for a formal object, in the sample instance of a generic unit
   end record;

   function Make
     (Name : Identifier.Tree;
      Is_Var : Boolean;
      Is_Const : Boolean;
      Is_Ref : Boolean;
      Is_Optional : Boolean;
      Obj_Type : Optional_Tree;
      Obj_Value : Optional_Tree;
      In_Region : Optional_Tree := Null_Optional_Tree;
      Is_Global : Boolean := False;
      Is_Move : Boolean := False)
      return Optional_Tree;
   --  Build up an object declaration

   function Num_Operands (T : Tree) return Natural;
   --  Return number of operands of given Tree

   function Nth_Operand (T : Tree; N : Positive) return Optional_Tree;
   --  Return Nth operand of given Tree

   procedure Set_Nth_Operand
     (T : in out Tree;
      N : Positive;
      New_Operand : Optional_Tree);
   --  Set Nth operand of given Tree

   function Kind (T : Tree) return Tree_Kind_Enum is (Obj_Decl_Kind);
   --  Return tree type as enum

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

end PSC.Trees.Obj_Decl;
