------------------------------------------------------------------------------
--                               A D A 2 0 2 X                              --
--                                                                          --
--                     Copyright (C) 2012-2021, AdaCore                     --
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

with Ada202x_Parser, Ada202x_Lex_IO, Ada202x_Lex, Ada202x_Tokens,
  Text_IO;
use  Ada202x_Parser, Text_IO;
with Ada202x_Lex_DFA;

with Ada_Strict_Parser, Ada_Strict_Subunits, Ada_Strict_Lex,
  Ada_Strict_Tokens;
with Ada_Strict_Lex_DFA;

with ParaSail_Parser, ParaSail_Lex_IO, ParaSail_Lex, Parasail_Tokens;
with ParaSail_Lex_DFA;

with PSC.Languages;
with PSC.Messages;
with PSC.Strings;
with PSC.Syntax;
with PSC.Trees.Semantics;
with PSC.Interpreter;
with PSC.Interpreter.Ada202x_Builtins;  --  Pull in Ada202x builtins
with PSC.Interpreter.Host_Math;
with PSC.Interpreter.Task_Builtins;     --  Tasks and protected objects
with PSC.Interpreter.Heap;
with PSC.Interpreter.Host_IO;           --  and those for Ada.Text_IO
with PSC.Interpreter.Streams;           --  Stream attributes
with PSC.Interpreter.Element_IO;        --  and Ada.Direct_IO
with PSC.Interpreter.C_Builtins;        --  Pull in builtins based on C library
with PSC.Interpreter.Math;
with PSC.Interpreter.Rational_Builtins;
with PSC.Interpreter.IO;  --  Pull in I/O builtins
with PSC.Trees.Semantics.Translator;  --  So will have translator primitives

with RL_C_Interface;  --  Pull in readline interface

with Ada.Command_Line; use Ada.Command_Line;
with Ada.Exceptions;

procedure Ada202x_Main is
--  Main procedure for Ada202x.

begin  --  Ada202x_Main

   PSC.Trees.Semantics.Set_Language (PSC.Languages.Ada202x);

   PSC.Syntax.Parse_Analyze_And_Interpret_All
     (Strict_Ada_Parser => 3,
      Parsers =>
       ((PSC.Languages.Ada202x,
         Ada202x_Lex.Init'Access,
         Ada202x_Lex_IO.Open_Input'Access,
         Ada202x_Lex_IO.Close_Input'Access,
         Ada202x_Parser.YYParse'Access,
         Ada202x_Tokens.Syntax_Error'Identity),
        (PSC.Languages.ParaSail,
         ParaSail_Lex.Init'Access,
         ParaSail_Lex_IO.Open_Input'Access,
         ParaSail_Lex_IO.Close_Input'Access,
         ParaSail_Parser.YYParse'Access,
         ParaSail_Tokens.Syntax_Error'Identity),
        (PSC.Languages.Ada202x,
         Ada_Strict_Lex.Init'Access,
         Ada_Strict_Subunits.Open_Input'Access,
         Ada_Strict_Subunits.Close_Input'Access,
         Ada_Strict_Parser.YYParse'Access,
         Ada_Strict_Tokens.Syntax_Error'Identity)));

end Ada202x_Main;
