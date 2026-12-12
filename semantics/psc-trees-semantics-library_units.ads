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
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

--  Table of the top-level library units (modules and stand-alone
--  operations) produced by the parser.
--  Parsing a file adds its units here, rather than straight to the library.
--  Before semantic analysis starts, the units that are needed are moved
--  into the library, in the order they were parsed.

package PSC.Trees.Semantics.Library_Units is

   type Unit_Origin is
     (Explicit_File,     --  A file named on the command line
      Search_File);      --  A file found by searching a directory
   --  Units from an Explicit_File are always needed.
   --  A unit from a Search_File is needed only if some needed unit
   --  depends on it.

   procedure Set_Origin (Origin : Unit_Origin);
   --  Set the origin recorded for units added from now on.
   --  Called by the driver before it parses each file.

   procedure Add_Unit (Unit : Optional_Tree; Is_Interface_Like : Boolean);
   --  Add a top-level module or operation to the table.
   --  Is_Interface_Like is True for a module interface or an operation
   --  declaration (as opposed to a body or an operation definition).

   procedure Take_Needed_Units (Interfaces, Bodies : in out Lists.List);
   --  Append each needed unit not already taken to Interfaces or to Bodies,
   --  according to whether it is interface-like, in the order the units
   --  were added, and mark it as taken.

end PSC.Trees.Semantics.Library_Units;
