------------------------------------------------------------------------------
--                          S T R I C T   A D A                             --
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

--  Subunits (RM 10.1.3) for the strict Ada parser.
--
--  A body stub ("... is separate;") is replaced by the text of its subunit
--  before the lexer sees it, since the rest of the front end has no notion of
--  a body in a different place from its declaration.  The subunits come from
--  the strict Ada files named on the command line, or from a file
--  "parent-name.adb" that is in the same directory as the stub or is found
--  with "-I".
--
--  The text given to the lexer has markers of the form $$number$$ wherever
--  the source position jumps, or for an item of a subunit's context clause.

package Ada_Strict_Subunits is

   procedure Open_Input (File : String);
   --  Open a source file for the lexer

   procedure Close_Input;

   type Marker_Kind is (Position_Marker, With_Marker, Use_Marker);

   function Kind_Of (Marker : String) return Marker_Kind;

   function Name_Of (Marker : String) return String;
   --  Return the name in a with clause or use clause

   procedure Set_Position (Marker : String);
   --  Set the current source position of PSC.Syntax

end Ada_Strict_Subunits;
