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

with PSC.Trees.Qualified_Name;
with PSC.Trees.Lists;
package PSC.Trees.Type_Decl is
   --  Representation for a declaration of a type

   type Formal_Class is
     (Not_Formal, Formal_Private, Formal_Derived, Formal_Discrete,
      Formal_Signed, Formal_Modular, Formal_Float, Formal_Fixed,
      Formal_Decimal, Formal_Array, Formal_Access, Formal_Interface,
      Formal_Incomplete);

   type Formal_Info is record
      Class       : Formal_Class := Not_Formal;
      Is_Limited  : Boolean := False;
      Is_Tagged   : Boolean := False;
      --  True for a private extension also
      Has_Unknown : Boolean := False;
      --  True if the declaration has "(<>)" for the discriminants
      Ancestor    : Optional_Tree;
      --  The ancestor subtype of a derived type
      Preelab     : Optional_Tree;
      --  The definition of the aspect Preelaborable_Initialization
   end record;
   --  How a formal type of a generic unit of strict Ada is declared, RM 12.5

   type Tree is new Trees.Tree with record
      Name : Optional_Tree;   --  Name is optional on param
      Is_New_Type : Boolean := False;
      Type_Definition : Optional_Tree;
      Partial_View : Optional_Tree;
      --  In strict Ada, the declaration of the private type or private
      --  extension that this one completes, or null.  It is not analyzed.
      Formal : Optional_Tree;
      --  In an instance of a generic unit of strict Ada, the declaration of
      --  the formal type, if this gives its actual type, or null
      Default : Optional_Tree;
      --  In a formal type of strict Ada, the name after "or use", or null.  In
      --  an instance, the same if this is the actual type, and in the generic
      --  unit itself for the declaration with which it is checked.
      Is_Incomplete : Boolean := False;
      --  True for a formal incomplete type of a generic unit of strict Ada,
      --  and in an instance for its actual parameter, which is not frozen
      Info : Formal_Info;
      --  For a formal type, and for the type that takes its place when the
      --  generic unit itself is analyzed
   end record;

   function Make
     (Name : Optional_Tree;   --  Name is optional on param
      Is_New_Type : Boolean := False;
      Type_Definition : Optional_Tree)
      return Optional_Tree;
   --  Build up a type declaration

   function Num_Operands (T : Tree) return Natural;
   --  Return number of operands of given Tree

   function Nth_Operand (T : Tree; N : Positive) return Optional_Tree;
   --  Return Nth operand of given Tree

   procedure Set_Nth_Operand
     (T : in out Tree;
      N : Positive;
      New_Operand : Optional_Tree);
   --  Set Nth operand of given Tree
   pragma No_Return (Set_Nth_Operand);

   function Kind (T : Tree) return Tree_Kind_Enum is (Type_Decl_Kind);
   -- Return tree type as enum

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

end PSC.Trees.Type_Decl;
