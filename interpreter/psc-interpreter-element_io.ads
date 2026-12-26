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

package PSC.Interpreter.Element_IO is
   --  Built-ins for the bodies of Ada.Sequential_IO and Ada.Direct_IO (in
   --  lib/ada_rts).
   --
   --  An open file is kept in memory as a sequence of elements, each of them
   --  a string of bytes, and written when it is reset or closed, or when the
   --  program ends.  The external file starts with the number of elements,
   --  and the bytes of each element follow their number.  Numbers take 8
   --  bytes.  See Encode in the body for the representation of values.
   --
   --  The conventions for file numbers and errors are those of
   --  PSC.Interpreter.Host_IO.
   pragma Elaborate_Body;
end PSC.Interpreter.Element_IO;
