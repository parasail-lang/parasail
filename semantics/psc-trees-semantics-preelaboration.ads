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
with PSC.Trees.Lists;
with PSC.Trees.Module;
with PSC.Trees.Obj_Decl;
with PSC.Trees.Operation;
with PSC.Trees.Property;
package PSC.Trees.Semantics.Preelaboration is
   --  The rules for preelaborated and pure library units in strict Ada, and
   --  for types with preelaborable initialization, RM 10.2.1.
   --  See design/rm_10_2_1_preelaboration_plan.md

   type Unit_Class is (Normal, Preelaborated, Pure);

   procedure Note_Unit
     (Name : Source_Positions.Source_Position; Class : Unit_Class;
      Value : Optional_Tree);
   --  The aspect Preelaborate or Pure is given for the library unit whose
   --  name is declared at the position.  Value is the definition of the
   --  aspect, and null for a pragma.

   procedure Note_Limited (Name : Source_Positions.Source_Position);
   --  There is a name in a limited with clause at the position

   procedure Check_Unit (Name : Optional_Tree; Imports : Lists.List);
   --  Check the units that the library unit Name depends on, if it is pure or
   --  preelaborated

   procedure Check_Object
     (T : Obj_Decl.Tree; From : Symbols.Region_Ptr);
   --  Check the elaboration of an object declaration, whose initial value has
   --  not been analyzed yet

   procedure Check_Package (T : Module.Tree; Region : Symbols.Region_Ptr);
   --  Check a declaration or body of a package, with the given region, after
   --  what is in it: the units that it depends on, its statements, its
   --  access types, and the types for which the aspect
   --  Preelaborable_Initialization is given

   procedure Check_Type_Aspects (From : Symbols.Region_Ptr);
   --  Check the types for which the aspect Preelaborable_Initialization is
   --  given in the package with the region From.  Check_Package does it, too.

   procedure Check_Aspect (Func : Operation.Tree; From : Symbols.Region_Ptr);
   --  If Func is the hidden function that has the aspect
   --  Preelaborable_Initialization of a type, then check that this is allowed
   --  in the region From

   procedure Check_Attribute (T : Property.Tree; From : Symbols.Region_Ptr);
   --  Check the prefix of the attribute Preelaborable_Initialization

   procedure Check_Actual
     (Mark, Value : Optional_Tree; Sym : Symbols.Sym_Ptr; What : String;
      From, Place : Symbols.Region_Ptr);
   --  Value is the definition of the aspect Preelaborable_Initialization of a
   --  formal type, or null.  Check the actual type Sym, which is named Mark
   --  and described by What, as seen in Place.

   function Has_Preelaborable_Initialization
     (Sym : Symbols.Sym_Ptr; From : Symbols.Region_Ptr) return Boolean;
   --  Return True if the type or subtype Sym has it, as seen in From

end PSC.Trees.Semantics.Preelaboration;
