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
with PSC.Trees.Operation;
with PSC.Trees.Semantics.Info;
package PSC.Trees.Semantics.Loop_Rules is
   --  Legality rules of strict Ada for loops with a procedural iterator, and
   --  for the aspects that go with them (RM 5.5.3)

   procedure Check_Aspects
     (Op_Sem : Info.Operation_Sem_Ptr; From : Symbols.Region_Ptr);
   --  Check the aspects Allows_Exit and Parallel_Iterator of a subprogram or
   --  entry that is declared in region From, also if they are not specified
   --  but the subprogram overrides one that has them.

   procedure Check_Call (Call : Optional_Tree; From : Symbols.Region_Ptr);
   --  Call is a procedure call that has been resolved.  If it is the call of
   --  the iterating procedure of a loop, then check the loop.  Check the
   --  subprograms that are passed to a procedure that calls them in parallel.

   function Has_Aspect
     (Op : Operation.Tree; Mark : String; From : Symbols.Region_Ptr)
      return Boolean;
   --  Return True if the aspect Mark, in lower case, is specified as True for
   --  Op.  This is for the aspects that the parser leaves in Op.Aspects.

   function Has_Aspect (Op_Sem : Info.Operation_Sem_Ptr; Mark : String)
     return Boolean;
   --  The same for the declaration of a subprogram, or for the one that is
   --  renamed

   function Static_Boolean
     (OT : Optional_Tree; From : Symbols.Region_Ptr; Known : out Boolean)
      return Boolean;
   --  Return the value of a Boolean expression, and set Known if it is static

end PSC.Trees.Semantics.Loop_Rules;
