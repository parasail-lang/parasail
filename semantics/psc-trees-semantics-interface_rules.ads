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

with PSC.Symbols;
with PSC.Trees.Invocation;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Semantics.Info;
with PSC.Trees.Type_Decl;
package PSC.Trees.Semantics.Interface_Rules is
   --  Legality rules of strict Ada for interface types and for the types
   --  that are derived from them (RM 3.9.4, 7.3, 9.1, 9.4, 12.5.1, 12.5.5),
   --  and for uses of abstract types (RM 3.9.3 (8))

   procedure Check_Type
     (T : Type_Decl.Tree; From : Symbols.Region_Ptr; Is_Limited : Boolean);
   --  Check the declaration T in region From, once its names are known.  This
   --  includes the private type or extension that it completes, and in an
   --  instance the formal type that it gives the actual type for.  Is_Limited
   --  is needed only then: it is True if the actual type is limited.

   function Are_Matching_Subtypes
     (Left : Optional_Tree; Left_From : Symbols.Region_Ptr;
      Right : Optional_Tree; Right_From : Symbols.Region_Ptr) return Boolean;
   --  Return True unless it is certain that the two subtypes, each named in
   --  its region, do not match statically (RM 4.9.1)

   function Have_Same_Values (Left, Right : Symbols.Sym_Ptr) return Boolean;
   --  Return True unless it is certain that two scalar subtypes of the same
   --  type do not match statically

   function Have_Same_Mode (Left, Right : Optional_Tree) return Boolean;
   --  Return True for two parameters with the same mode

   function Designated_Mark (Mark : Optional_Tree) return Optional_Tree;
   --  If Mark is the tree for an access definition, then return the name of
   --  the designated subtype, else null.  See Access_To in ada_strict.y.

   procedure Check_Object (Obj : Obj_Decl.Tree; From : Symbols.Region_Ptr);
   --  Check that the type of the object, component or formal object that is
   --  declared by Obj in region From is not abstract

   procedure Check_Operation
     (Op_Sem : Info.Operation_Sem_Ptr; From : Symbols.Region_Ptr);
   --  Check the declaration of a subprogram in region From.  A function with
   --  an abstract result type must be abstract, and a primitive subprogram of
   --  an interface must be abstract or a null procedure.

   procedure Check_Not_Abstract
     (Mark : Optional_Tree; From : Symbols.Region_Ptr; What : String);
   --  Report it if the type that Mark denotes is abstract.  What is something
   --  like "The type of an object".

   function Is_Limited (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True for a type that is limited by its own declaration or by that
   --  of an ancestor, and not only since a component is.  Limitedness is not
   --  inherited from an interface.

   function Is_Task_Type (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True for a type declared as a task type, or as a synchronized or
   --  task interface

   procedure Check_Requeue
     (Call : Invocation.Tree; From : Symbols.Region_Ptr);
   --  If Call is what the parser has made for a requeue statement, then check
   --  that the target has no parameters, or the same as the entry or accept
   --  statement that it is in, RM 9.5.4 (5).  Do this before the call of
   --  Strict_Ada.Resolve_Requeue.

   procedure Check_Select_Target
     (Call : Invocation.Tree; From : Symbols.Region_Ptr);
   --  Call is the first statement of an alternative of a select statement, but
   --  not a call of an entry or of a primitive procedure of a limited
   --  interface.  Check that it can be a call of an entry that is renamed as a
   --  procedure, RM 9.7.2 (3.2/3).

   procedure Check_Trigger
     (Call : Invocation.Tree; From : Symbols.Region_Ptr);
   --  If Call is the triggering statement of an asynchronous select, then
   --  check the same, RM 9.7.4 (4)

end PSC.Trees.Semantics.Interface_Rules;
