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

with PSC.Trees.Invocation;
with PSC.Trees.Lists;
with PSC.Trees.Obj_Decl;
package PSC.Trees.Semantics.Slice_Views is
   --  Renaming of a slice of a variable in strict Ada, RM 8.5.1.
   --
   --  The parser turns "S : T renames V (L .. H);" into
   --
   --     S@Whole renames V;
   --     S@Range : constant := "slice_range" (S@Whole, L .. H);
   --     S@First : constant := "slice_first" (S@Whole, S@Range);
   --     S@Last  : constant := "slice_last" (S@Whole, S@Range);
   --     S : T renames S@Whole (S@First .. S@Last);
   --
   --  If V is a variable, then S (I) is replaced by S@Whole (I), after a
   --  check of I, and S by S@Whole (S@First .. S@Last) where it is used, so
   --  that an assignment changes V.  Otherwise S is a constant with a copy.

   Any_Views : Boolean := False;
   --  Set to True if there is such a renaming

   function Declarations (Name, Obj_Type, Slice : Optional_Tree)
     return Lists.List;
   --  Return these declarations, where S is Name and Slice is V (L .. H)

   function Is_View (Decl : Obj_Decl.Tree) return Boolean;
   --  Return True if Decl is the last of the declarations above

   function Is_Whole (Decl : Obj_Decl.Tree) return Boolean;
   --  Return True if Decl is the first of them

   function Find (Name : Optional_Tree; From : Symbols.Region_Ptr)
     return Symbols.Sym_Ptr;
   --  If Name denotes a view of a slice of a variable, then return the symbol
   --  of S above, else null

   procedure Add_Alias (Alias, View : Symbols.Sym_Ptr);
   --  Alias is a renaming of all of View

   function Whole_Slice
     (View : Symbols.Sym_Ptr; From : Symbols.Region_Ptr;
      Pos : Source_Positions.Source_Position) return Optional_Tree;
   --  Return S@Whole (S@First .. S@Last)

   procedure Expand
     (T : in out Invocation.Tree; From : Symbols.Region_Ptr);
   --  If T is S (I), S (L .. H) or Set_Slice (S, L .. H, Value), and S is a
   --  view of a slice of a variable, then make T refer to the variable.
   --  Do this also if T is V (L .. H) (I) and V is the name of a variable.

   function Is_Constant
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if Name is the simple or expanded name of a constant

   function Is_Slice (Name : Optional_Tree) return Boolean;
   --  Return True for V (L .. H)

   procedure Find_Range
     (Name : Optional_Tree; From : Symbols.Region_Ptr);
   --  If Name is V (T), where T is a scalar subtype and V is not a type, then
   --  change it to V (T'First .. T'Last)

   function Sliced_Array (Name : Optional_Tree) return Optional_Tree;
   --  Return a copy of Name that is not resolved, with V for V (L .. H)

   procedure Expand_Name
     (Name : in out Optional_Tree; From : Symbols.Region_Ptr);
   --  If Name denotes such a view, then replace it by the slice

end PSC.Trees.Semantics.Slice_Views;
