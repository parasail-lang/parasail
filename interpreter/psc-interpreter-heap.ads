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

package PSC.Interpreter.Heap is
   --  Built-ins for access types (A2X.Core.Access_Values in lib/aaa.a2i).
   --
   --  An access value is the address of the word that holds the designated
   --  object, that is, the same thing as a "ref" parameter.  The null access
   --  value is Null_Value.  Bits above the address identify an access value
   --  produced by an allocator, and hold the generation of the heap cell, so
   --  that a use after Unchecked_Deallocation can be detected.
   --
   --  A class-wide object is represented by a wrapper that identifies the
   --  type.  So if an access value for an object of a specific tagged type is
   --  converted to an access-to-class-wide type, the result designates an
   --  "alias", which is a permanent cell with a wrapper and with the original
   --  access value.
   pragma Elaborate_Body;

   function Specific_Object (Acc : Word_Type) return Word_Ptr;
   --  Acc designates an object of a tagged type or class.  Return the address
   --  of the word for the object without its class-wide view.  Raise
   --  Constraint_Error if Acc is null.

   function Class_View (Specific, Class : Type_Descriptor_Ptr)
     return Type_Descriptor_Ptr;
   --  Return the type of the objects of type Specific that are viewed as
   --  objects of the class-wide type Class
end PSC.Interpreter.Heap;
