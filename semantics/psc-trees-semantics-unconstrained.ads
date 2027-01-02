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
with PSC.Trees.Obj_Decl;
package PSC.Trees.Semantics.Unconstrained is
   --  Indefinite subtypes, and objects of strict Ada whose bounds,
   --  discriminants or tag can change (AI22-0148-3).
   --  See design/rm_3_3_unconstrained_objects_plan.md

   AI_Name : constant String := "AI22-0148-3";

   function Is_Unconstrained_Array (Sym : Symbols.Sym_Ptr) return Boolean;
   --  Return True if Sym is an array subtype without bounds

   function Is_Definite (Mark : Optional_Tree; From : Symbols.Region_Ptr)
     return Boolean;
   --  Return True if the subtype Mark, seen from region From, is definite,
   --  RM 3.3 (23/5).  An array subtype is indefinite if it is unconstrained,
   --  or if the subtype of its components is indefinite and has no implicit
   --  initial value.

   function Has_Initial_Value
     (Mark : Optional_Tree; From : Symbols.Region_Ptr;
      Is_Limited : Boolean := False) return Boolean;
   --  Return True if an object of the subtype Mark does not need an explicit
   --  initial value: if the subtype is definite, or an unconstrained array,
   --  which starts as an empty one unless it is limited

   procedure Check_Variable
     (T : in out Obj_Decl.Tree; From : Symbols.Region_Ptr;
      Is_Limited : Boolean);
   --  T declares a variable without an initial value.  Complain if it needs
   --  one, RM 3.3.1 (5/2).  Is_Limited tells whether its type is limited.

   procedure Check_Component
     (T : Obj_Decl.Tree; From : Symbols.Region_Ptr; Is_Limited : Boolean);
   --  Likewise, for a component of a record or protected type

   procedure Check_Array_Type
     (Sym : Symbols.Sym_Ptr; From : Symbols.Region_Ptr);
   --  Note the use of an indefinite subtype for the components

   procedure Check_Allocator
     (Mark : Optional_Tree; From : Symbols.Region_Ptr;
      Is_Legal : out Boolean);
   --  Mark is the subtype of an allocator without a constraint or an initial
   --  value.  Complain if it is not definite, RM 4.8 (4).

   type Aspect_Value is (Is_True, Is_False);

   function Constrained_Aspect
     (Name : Optional_Tree; From : Symbols.Region_Ptr) return Aspect_Value;
   --  Return the aspect Constrained of the object Name, which has not been
   --  analyzed.  Is_False means that an assignment to the object can change
   --  its bounds or discriminants.

end PSC.Trees.Semantics.Unconstrained;
