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
with PSC.Trees.Type_Decl;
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
     (Aspects : Lists.List; From : Symbols.Region_Ptr;
      Inside : Symbols.Region_Ptr := null);
   --  Check the aspect Global of a package or an access-to-subprogram type.
   --  Inside is the region of a package, for the names in Nonblocking.
   --  Nothing but the errors in the aspect itself is checked.

   function Implementation_Error
     (Unit_Op, Old : Symbols.Sym_Ptr; Name, Whose : String)
      return String;
   --  Unit_Op is the entry or protected subprogram Name, and implements Old,
   --  a primitive subprogram of the interface Whose.  Return a message if its
   --  aspect Nonblocking (RM 9.5 (54/5)) or Global (RM 6.1.2) does not allow
   --  that, else "".

   procedure Get_Nonblocking
     (Prefix : Optional_Tree; From : Symbols.Region_Ptr;
      Value, Known : out Boolean);
   --  Set Value to Prefix'Nonblocking, where Prefix is a subprogram, subtype,
   --  package or formal parameter.  Within a generic unit the value is True
   --  for a formal parameter without the aspect, since the actual parameters
   --  decide, RM 9.5 (36/5).  Known is False if it is something else.

   function Is_Null (Op_Sem : Info.Operation_Sem_Ptr) return Boolean;
   --  Return True if the aspect Global of the subprogram is null, also by
   --  default

   procedure Check_Body (Op_Sem : Info.Operation_Sem_Ptr);
   --  Op_Sem is a subprogram, entry or task whose body has been resolved.
   --  Check that the variables it uses are identified by its Global aspect,
   --  and check the access-to-subprogram values that it makes.

   type Conflict_Checks is (No_Conflicts, Known_Conflicts, All_Conflicts);

   type Conflict_Policy is record
      In_Parallel : Conflict_Checks := All_Conflicts;
      In_Tasks    : Conflict_Checks := No_Conflicts;
   end record;
   --  The policy that a pragma Conflict_Check_Policy gives, or the default
   --  (RM 9.10.1)

   procedure Set_Policy
     (Pos, Start, Iterable : Source_Positions.Source_Position;
      Checks : Conflict_Checks);
   --  Have the parallel construct checked whose tree has position Pos, or the
   --  body of a task whose name has it.  Its
   --  first token is at Start.  Iterable is the position of the name or range
   --  in the iterator of a loop.

   procedure Add_Defaults
     (Aspects : in out Lists.List; From : Symbols.Region_Ptr);
   --  Aspects are those of an instance of a generic unit that is declared in
   --  From.  Add the aspects that the generic unit has by default.

   procedure Check_Actual (Op_Sem : Info.Operation_Sem_Ptr);
   --  Op_Sem might be a formal subprogram in an instance.  Check that the
   --  actual subprogram is nonblocking if the formal subprogram is.

   procedure Check_Type (T : Type_Decl.Tree; From : Symbols.Region_Ptr);
   --  T gives a formal type its meaning in an instance.  Check that the
   --  actual type is nonblocking if the formal type is.

   function Is_Local_Package_Region (Region : Symbols.Region_Ptr)
     return Boolean;
   --  Return True for the region of a package within a subprogram

   procedure Check_Object (Obj : Obj_Decl.Tree; From : Symbols.Region_Ptr);
   --  Obj, which is declared in package region From, has been resolved.
   --  Check the access-to-subprogram values in its initial value.

end PSC.Trees.Semantics.Globals;
