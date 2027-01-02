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
   --  An object belongs to a stack frame, which is identified by the address
   --  of its local area, and to a scope within it, which has a number.
   --  Execute finalizes the objects of its frame when it is done, normally or
   --  not.  Compiled code calls Finalize_Compiled_Frame for this.
   --
   --  A null Frame stands for Context.Local_Area.  Compiled frames share a
   --  Context, which does not know their local areas, so they pass their own.
   --
   --  An object that is being initialized is also on the stack, or its parts
   --  are, so that the parts that are done are finalized if an exception stops
   --  the initialization.  A complete object is a single entry.  See
   --  design/ada_finalization_plan.md.
   --
   --  Allocated objects and library-level objects are "permanent": they are
   --  finalized at the end of the program.  But if the Finalize operation of
   --  an allocated object is declared in a subprogram, the object is finalized
   --  when that frame is left, since Finalize can refer to it.

   procedure Mark_Constrained (Value : Word_Type);
   --  Mark the large object Value as constrained, unless it is null; see
   --  Lifetime_Action

   procedure Perform
     (Context : in out Exec_Context;
      Action  : Lifetime_Action;
      Object  : Word_Ptr;
      Scope   : Scope_Number := 0;
      Frame   : Word_Ptr := null);
   --  Perform the given action on the object held by the given word.  Object
   --  is ignored for Finalize_Scope.

   function Height (Server_Index : Thread_Server_Index) return Natural;
   pragma Inline (Height);
   --  Return the current height of the stack of the given server

   function Has_Objects
     (Context : Exec_Context; Frame : Word_Ptr := null) return Boolean;
   --  Return True if there are objects to be finalized in the frame, or
   --  allocated objects that might have to be finalized with it

   procedure Note_Enclosing_Frame
     (Context : Exec_Context; Routine : Routine_RW_Ptr; Frame : Word_Ptr);
   --  The routine, which is an operation of a type, is elaborated in the
   --  given frame of the current server; see PSC.Interpreter.Elaborations.
   --  Finalize_Frame has to be called for the frame.

   procedure Finalize_Frame
     (Context    : in out Exec_Context;
      Has_Failed : access Boolean := null;
      Frame      : Word_Ptr := null);
   --  The frame is being left.  Finalize its objects, and then the allocated
   --  objects whose Finalize operation belongs to it.  See Finalize_Scope for
   --  Has_Failed.

   procedure Finalize_Scope
     (Context    : in out Exec_Context;
      Scope      : Scope_Number := 0;
      Has_Failed : access Boolean := null;
      Frame      : Word_Ptr := null);
   --  Finalize the objects of the frame that belong to the given scope
   --  or to one within it; by default, all objects of the frame.  If a
   --  finalization raises an exception, go on, and raise Program_Error at the
   --  end.  But if Has_Failed is not null, an exception is being propagated
   --  already, so set Has_Failed to True instead.

   procedure Forget_Above
     (Server_Index : Thread_Server_Index; Height : Natural);
   --  An exception has left compiled frames, whose objects do not exist any
   --  more.  Remove the entries above the given height from the stack.

   procedure Take_Failure
     (Server_Index : Thread_Server_Index; Has_Failed : out Boolean);
   --  Return True if Clean_Up has to replace an exception that is not an
   --  occurrence of the program yet, but a failed check of compiled code.
   --  Raise_Failure_In_Program calls this when it creates the occurrence.

   procedure Clean_Up
     (Context : in out Exec_Context;
      Object  : Word_Ptr := null;
      Skip    : Natural := 0;
      Frame   : Word_Ptr := null;
      Has_Failed : access Boolean := null);
   --  An exception is being propagated.  Finalize the object, whose
   --  initialization it has stopped, or all objects of the current frame if
   --  Object is null.  Hold off an abort.  If a finalization raises an
   --  exception, set Has_Failed to True; if Has_Failed is null, replace the
   --  exception being propagated by Program_Error (RM 7.6.1 (19)).  Skip
   --  is the number of controlled objects within the object, including itself,
   --  that are left out because they were not initialized, starting with the
   --  one that would come first.

   procedure Finalize_Object
     (Context : in out Exec_Context; Object : Word_Ptr);
   --  Finalize the object, and then its components

   procedure Register_Permanent
     (Object : Word_Ptr;
      Name   : Strings.U_String := Strings.Null_U_String;
      Module : Type_Descriptor_Ptr := null;
      Owner  : Word_Ptr := null);
   --  Finalize the object when the frame Owner is left, or at the end of the
   --  program if Owner is null, unless Unregister is called before.  If there
   --  is nothing to finalize in it, then only remember its name, provided
   --  that it has one and has tasks or protected objects as parts.

   type Named_Object is record
      Name   : Strings.U_String := Strings.Null_U_String;
      Module : Type_Descriptor_Ptr := null;
   end record;

   function Nth_Named (Index : Positive) return Named_Object;
   --  Return the Name and Module of the given one of the objects that were
   --  registered with a name, in that order, or (others => <>) if there are
   --  fewer.

   procedure Register_Allocated
     (Context : in out Exec_Context;
      Object  : Word_Ptr;
      Frame   : Word_Ptr := null);
   --  The same for an allocated object.  Determine the collection or frame
   --  that owns it.

   function Is_Permanent (Object : Word_Ptr) return Boolean;
   --  Return True if the object is registered, or if its name is remembered

   procedure Unregister (Object : Word_Ptr);

   procedure Finalize_Permanent (Context : in out Exec_Context);
   --  Finalize the objects given to Register_Permanent, the last one first

end PSC.Interpreter.Finalization;
