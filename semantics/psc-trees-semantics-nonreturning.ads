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
with PSC.Trees.Semantics.Info;
private package PSC.Trees.Semantics.Nonreturning is

   --  Nonreturning subprograms in strict Ada, RM 6.5.1.  These are only of
   --  use if PSC.Ada_Aspects.Has_No_Return.

   use PSC.Trees.Semantics.Info;

   Null_Mark : constant String := "is@null";
   --  The parser adds an aspect with this name to a null procedure

   Instance_Mark : constant String := "no_return@instance";
   --  An instance of a generic subprogram has an aspect with this name if it
   --  has an aspect specification for No_Return

   function Is_Nonreturning (Op_Sem : Operation_Sem_Ptr) return Boolean;
   --  Return True if No_Return is True for the subprogram.  If this is a
   --  body, then the aspect is that of the declaration.

   function Is_Raise (OT : Optional_Tree) return Boolean;
   --  Return True for what the parser makes of a raise expression

   procedure Check_Declaration
     (Op_Sem : Operation_Sem_Ptr; From : Symbols.Region_Ptr);
   --  Check a subprogram declaration, or a body that acts as one

   procedure Check_Body (Op_Sem : Operation_Sem_Ptr);
   --  Check a null procedure, and that the aspect is not specified for a body
   --  that completes a declaration

   procedure Check_Renaming (Op_Sem : Operation_Sem_Ptr);
   --  Op_Sem.Equiv_To has been resolved.  This is for an actual subprogram.

   procedure Check_Renaming_As_Body (Op_Sem : Operation_Sem_Ptr);
   --  Op_Sem is for a procedure.  Its body, which has been resolved, is a call
   --  of the renamed one.

   procedure Check_Return
     (Stmt : Optional_Tree; Value, Resolved : Optional_Tree;
      Op_Sem : Operation_Sem_Ptr; Is_Extended : Boolean);
   --  Check a return statement that applies to Op_Sem.  Value is what the user
   --  wrote, or a null tree if that is nothing.  Resolved is the same after it
   --  was resolved, perhaps with checks around it.

end PSC.Trees.Semantics.Nonreturning;
