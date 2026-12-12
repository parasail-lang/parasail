------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2013, AdaCore                     --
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

with PSC.Strings;
with PSC.Source_Positions;
package PSC.Trees.Identifier is

   type Tree is new Trees.Tree with record
      Str : Strings.U_String;
   end record;

   type Make_Hook_Type is access procedure (Str : Strings.U_String);
   Make_Hook : Make_Hook_Type := null;
   --  If not null, called with the string of every identifier tree made.
   --  Set while parsing, to record which names each library unit uses.

   function Make
     (Str : Strings.U_String;
      Source_Pos : Source_Positions.Source_Position :=
     Source_Positions.Null_Source_Position)
      return Optional_Tree;
   --  Build up an identifier Tree

   function Make
     (Id : String;
      Source_Pos : Source_Positions.Source_Position :=
     Source_Positions.Null_Source_Position)
      return Optional_Tree;
   --  Build up an identifier Tree

   function Kind (T : Tree) return Tree_Kind_Enum is (Identifier_Kind);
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

end PSC.Trees.Identifier;
