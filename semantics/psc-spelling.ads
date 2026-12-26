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

package PSC.Spelling is

   --  Used to suggest what was meant when a word is not known

   function Distance (Left, Right : String) return Natural;
   --  Return the number of letters to add, remove, change, or swap with the
   --  next one, to get from one word to the other.  Case matters.

   Ada_Reserved_Words : constant String :=
     "abort abs abstract accept access aliased all and array at begin body "
     & "case constant declare delay delta digits do else elsif end entry "
     & "exception exit for function generic goto if in interface is limited "
     & "loop mod new not null of or others out overriding package parallel "
     & "pragma private procedure protected raise range record rem renames "
     & "requeue return reverse select separate some subtype synchronized "
     & "tagged task terminate then type until use when while with xor";

   function Is_Close (Left, Right : String) return Boolean;
   --  Return True if the words differ, but so little that one could be a
   --  misspelling of the other.  One difference is allowed in a short word,
   --  and two if both have at least six letters.  In a word of two letters
   --  they can only be swapped.

end PSC.Spelling;
