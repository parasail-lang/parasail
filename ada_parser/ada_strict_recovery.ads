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

--  Error recovery for the strict Ada parser.
--
--  This package sits between the lexer and the parser.  It reads all of the
--  tokens of a file, and runs the parsing tables over them without doing any
--  of the actions.  At an error it tries a number of repairs, makes the best
--  one in the list of tokens, and reports it.  The parser then reads the
--  repaired list, and so never sees a syntax error.
--
--  See design/ada_error_recovery_plan.md.

with Ada_Strict_Tokens;
with PSC.Source_Positions;
package Ada_Strict_Recovery is

   procedure Init;
   --  Called before each source file

   function YYLex return Ada_Strict_Tokens.Token;
   --  Return the next token for the parser, and set YYLVal.
   --  The first call reads the whole file, and repairs the syntax errors.

   procedure Note_Subunit_Context (Name : String; Is_Use : Boolean);
   --  Called by the lexer for an item in the context clause of a subunit.
   --  It is passed on to the parser when it reaches the next token.

   procedure Report
     (Message : String; Pos : PSC.Source_Positions.Source_Position);
   --  Report a syntax error, and count it

end Ada_Strict_Recovery;
