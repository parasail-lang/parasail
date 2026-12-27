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

with PSC.Source_Positions;
with PSC.Symbols;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Semantics.Info;
package PSC.Trees.Semantics.Globals is
   --  Legality rules of strict Ada for the aspects Global and Global'Class
   --  (RM 6.1.2).  Nothing in this package has an effect when a program runs.
   --
   --  The parser makes "Global@" (Mode => (Name, ...), ...) of a
   --  global_aspect_definition, where Mode is one of the identifiers "in",
   --  "out" and "in out", and a name can also be "all@" or "synchronized@".
   --  Any other value, except for null, is taken for Unspecified.

   Is_Used : Boolean := False;
   --  Set by the parser when it finds one of the aspects.  There is nothing
   --  to check without them.

   function Is_In_Library
     (Pos : Source_Positions.Source_Position) return Boolean;
   --  Return True if Pos is in the run-time library for strict Ada, or in the
   --  instance of a generic unit of it.  Its aspects are used to check the
   --  callers, but the library itself is not checked, unless the environment
   --  variable A2XI_CHECK_LIBRARY exists.

   procedure Check_Aspects
     (Op_Sem : Info.Operation_Sem_Ptr; From : Symbols.Region_Ptr);
   --  Check the aspects Global and Global'Class of a subprogram or entry that
   --  is declared in region From, also against those of the subprograms that
   --  it overrides, and the assertions that apply to it.

   procedure Check_Aspects
     (Aspects : Lists.List; From : Symbols.Region_Ptr);
   --  Check the aspect Global of a package or an access-to-subprogram type.
   --  Nothing but the errors in the aspect itself is checked.

   procedure Check_Body (Op_Sem : Info.Operation_Sem_Ptr);
   --  Op_Sem is a subprogram, entry or task whose body has been resolved.
   --  Check that the variables it uses are identified by its Global aspect,
   --  and check the access-to-subprogram values that it makes.

   procedure Check_Object (Obj : Obj_Decl.Tree; From : Symbols.Region_Ptr);
   --  Obj, which is declared in package region From, has been resolved.
   --  Check the access-to-subprogram values in its initial value.

end PSC.Trees.Semantics.Globals;
