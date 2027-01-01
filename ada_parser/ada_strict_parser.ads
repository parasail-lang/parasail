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

--  Parser for strict Ada.  See ada_strict.y.

with PSC.Source_Positions;
with Ada_Strict_Tokens;
package Ada_Strict_Parser is

   procedure Init;
   --  Called (by the lexer's Init) before each source file

   procedure Note_Subunit_Context
     (Name : String; Is_Use : Boolean;
      Pos, After : PSC.Source_Positions.Source_Position);
   --  Take note of a name at Pos in the with clause (or if Is_Use is True, the use
   --  clause) of the subunit of the current unit whose stub has "is" at After

   procedure Yyparse;

   procedure Yyerror (S : String := "syntax error";
     At_Token : Ada_Strict_Tokens.YYSType :=
       (Ada_Strict_Tokens.Optional, Is_Present => False));

end Ada_Strict_Parser;
