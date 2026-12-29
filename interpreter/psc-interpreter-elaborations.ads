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

package PSC.Interpreter.Elaborations is
   --  Frames in which operations of local types are elaborated.
   --
   --  An operation of a type that is declared within a subprogram (in strict
   --  Ada) uses the objects of the frame that has elaborated the type.  But a
   --  type has only one descriptor, even if the subprogram is recursive or
   --  several tasks execute it.  So a call that finds the operation through
   --  the descriptor has to find the frame as well.
   --
   --  Routine.Enclosing_Frame is null if the routine is not elaborated in any
   --  frame, the address of the frame if there is one, and Several_Frames
   --  otherwise.  Each server also has a stack of its elaborations.  Leaving a
   --  frame removes those of the frame.

   type Serial_Number is range 0 .. 2 ** 62;
   --  The elaborations are numbered in the order in which they occur

   function Last_Serial return Serial_Number;
   --  The number of the last elaboration

   type Elaboration is record
      Frame  : Word_Ptr := null;
      Serial : Serial_Number := 0;
   end record;
   No_Elaboration : constant Elaboration := (null, 0);

   procedure Add
     (Server  : Thread_Server_Index;
      Routine : Routine_RW_Ptr;
      Frame   : Word_Ptr);
   --  The routine is elaborated in the given frame of the server.  This has
   --  no effect if the innermost frame of the server is the given one and the
   --  routine has been elaborated in it before.

   function Is_Innermost
     (Server : Thread_Server_Index; Frame : Word_Ptr) return Boolean;
   --  Return True if there are elaborations for the server, and the last one
   --  is in the given frame

   procedure Remove (Server : Thread_Server_Index; Frame : Word_Ptr);
   --  The frame is left.  Forget its elaborations.

   function Find
     (Context    : Exec_Context;
      Routine    : Routine_Ptr;
      Local_Area : Word_Ptr := null) return Elaboration;
   --  Return the elaboration that a call of the routine refers to, or
   --  No_Elaboration.  Local_Area is that of the caller, or null if it is not
   --  known.  Context.Local_Area is not used, since it means nothing if the
   --  caller is compiled or built in.  If there are several:
   --   - The caller can be nested in the right frame, so look at Local_Area
   --     and those that enclose it.
   --   - Otherwise take the last one of the task that makes the call.
   --   - If it has none, do the same for the task that has created it, but
   --     ignore what happened after that.
   --  This cannot be right if the operand of a dispatching call is an object
   --  of an outer execution of a recursive subprogram.

private

   Serial_Counter : Serial_Number := 0;
   pragma Atomic (Serial_Counter);

   function Last_Serial return Serial_Number is (Serial_Counter);
   --  This is completed here since the elaboration of the body of
   --  PSC.Interpreter.Tasking calls it, and the body of this package depends
   --  on that one

end PSC.Interpreter.Elaborations;
