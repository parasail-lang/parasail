------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2022, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE.                            --
--                                                                          --
-- As a special exception under Section 7 of GPL version 3, you are granted --
-- additional permissions described in the GCC Runtime Library Exception,   --
-- version 3.1, as published by the Free Software Foundation. See           --
-- documentation/COPYING3 and documentation/GCC_RUNTIME3_1 for details.     --
--                                                                          --
-- In particular,  you can freely  distribute your programs  built with     --
-- the ParaSail, Sparkel, Javallel, or Parython compiler, including any     --
-- required library run-time units written in Ada or in any of the above    --
-- languages, using any licensing terms  of your choosing.                  --
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

package PSC.Ada_Aspects is

   --  The language-defined aspects of Ada (RM K.1), and what this
   --  implementation does with them.  Used by the strict Ada parser to report
   --  aspects that are not known or have no effect.
   --  See design/rm_13_1_1_aspect_reports_plan.md.
   --  When an aspect gets implemented, change its entry in the body.

   type Entity_Kind is
     (A_Type, A_Subprogram_Access_Type, A_Subtype, An_Object, A_Component,
      A_Parameter, A_Subprogram, A_Protected_Subprogram, An_Entry, A_Package,
      A_Task, A_Protected_Unit, An_Exception, An_Instance, A_Renaming, A_Body,
      A_Formal_Type, A_Formal_Object, A_Formal_Subprogram, A_Formal_Package,
      A_Parallel_Loop,
      A_Clause);
   --  A_Clause is for an attribute definition clause, whatever the entity

   type Status is
     (Fine,
      Unknown,
      No_Effect,       --  Ignoring it can change the meaning of the program
      Not_Supported,   --  The program cannot work without it
      Not_Allowed);    --  The RM does not permit it for the entity

   function Status_Of (Aspect : String; Kind : Entity_Kind) return Status;
   --  Return the status of an aspect for a kind of entity.  Case does not
   --  matter, and 'Class is left out.

   function Is_Boolean (Aspect : String) return Boolean;
   --  Return True if "with Aspect" means the same as "with Aspect => True"

   function Image (Kind : Entity_Kind) return String;
   --  Return "a subtype", "an entry" and so on

   function Hint (Aspect : String) return String;
   --  Return "; did you mean XXX?" if Aspect resembles a known aspect, else ""

   Has_Class_Contracts : Boolean := False;
   --  True if Pre'Class or Post'Class has been specified

   Has_Stable_Properties : Boolean := False;
   --  True if Stable_Properties or Stable_Properties'Class has been specified

   Has_Access_Contracts : Boolean := False;
   --  Whether there is an access-to-subprogram type with Pre or Post

   Has_No_Return : Boolean := False;
   --  Whether No_Return has been specified for some subprogram

   Has_Invariants : Boolean := False;
   --  Whether some type has the aspect Type_Invariant

   Has_Default_Conditions : Boolean := False;
   --  Whether some type has the aspect Default_Initial_Condition

   function Has_Conditions return Boolean is
     (Has_Invariants or else Has_Default_Conditions);

   Ignore_Assertions : Boolean := False;
   --  Set by "-assertions ignore".  True means that the assertion policy is
   --  Ignore where no pragma Assertion_Policy applies.  This does not concern
   --  the units of the library, as their assertions are part of what they do.

   Warnings_Off : Boolean := False;
   --  True for the flag "-no-aspect-warnings"

end PSC.Ada_Aspects;
