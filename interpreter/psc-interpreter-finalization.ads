------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2021, AdaCore                     --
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

private package PSC.Interpreter.Finalization is
   --  Initialization, adjustment and finalization of controlled objects
   --  (RM 7.6), as requested by a Lifetime_Op.
   --
   --  Each server has a stack of the objects that will have to be finalized.
   --  Execute remembers the height of the stack when it starts, and finalizes
   --  the objects above that when it is done, normally or not.  Within one
   --  invocation of Execute, a scope is identified by the address of its first
   --  local variable.

   procedure Perform
     (Context : in out Exec_Context;
      Action  : Lifetime_Action;
      Object  : Word_Ptr;
      Mark    : Natural);
   --  Perform the given action on the object held by the given word.
   --  Mark is the height of the stack when the current Execute started.

   function Height (Server_Index : Thread_Server_Index) return Natural;
   pragma Inline (Height);
   --  Return the current height of the stack of the given server

   procedure Finalize_Down_To
     (Context    : in out Exec_Context;
      Mark       : Natural;
      Scope      : Word_Ptr := null;
      Is_Failure : Boolean := False);
   --  Finalize the objects above Mark, or only those whose address is at least
   --  that of Scope, if it is not null.  If Is_Failure is True, an exception
   --  is being propagated, so ignore the ones raised by a finalization.

   procedure Finalize_Object
     (Context : in out Exec_Context; Object : Word_Ptr);
   --  Finalize the object, and then its components

   procedure Register_Permanent (Object : Word_Ptr);
   --  Finalize the object at the end of the program, unless Unregister is
   --  called.  Do nothing if there is nothing to finalize in it.

   procedure Unregister (Object : Word_Ptr);

   procedure Finalize_Permanent (Context : in out Exec_Context);
   --  Finalize the objects given to Register_Permanent, the last one first

end PSC.Interpreter.Finalization;
