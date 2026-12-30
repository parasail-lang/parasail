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
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

with Ada.Exceptions;
with PSC.Languages;
with PSC.Strings;
with PSC.Source_Positions;
package PSC.Syntax is

   Lines          : Natural := 0;
   Char_Count     : Natural := 0;
   Col_Count      : Natural := 0;
   Cur_File       : Strings.U_String := Strings.Null_U_String;
   Trace          : Boolean := False;
   Spaces_Per_Tab : Positive := 8;  --  Can be overridden
   Echo_Input     : Boolean := True;  --  Can be overridden

   function Cur_Source_Pos return Source_Positions.Source_Position;
   --  Return File/Lines/Char_Count as a source-position

   procedure Display_Linenum;
   --  Display current line number for listing

   procedure Echo_Token (Token : String);
   --  Update Char_Count/Col_Count, and display current token
   --  if Echo_Input.

   function Canonical_Spelling (Id : String) return Strings.U_String;
   --  Return the spelling used for all identifiers that differ from Id
   --  only in case, namely the first one seen (here or in Note_Spelling),
   --  or one in lower case if "-fold-case" was given.
   --  Used by the strict Ada parser, since names are case sensitive in the
   --  rest of the system.

   procedure Note_Spelling (Id : String);
   --  Note that Id was used in a language where case matters, so that
   --  strict Ada source can refer to it in any case

   type Acc_Proc is access procedure;
   type Acc_Open_Proc is access procedure (File : String);

   type Parser_Operations is record
      Language : PSC.Languages.Language_Enum;
      Lexer_Init : Acc_Proc;
      Lexer_Open_Input : Acc_Open_Proc;
      Lexer_Close_Input : Acc_Proc;
      YYParse : Acc_Proc;
      Syn_Err : Ada.Exceptions.Exception_Id;
   end record;

   type Parser_Array is array (Positive range <>) of Parser_Operations;

   procedure Parse_Analyze_And_Interpret_All
     (Parsers : Parser_Array; Strict_Ada_Parser : Natural := 0);
   --  Main driver for the ParaSail family of interpreters:
   --  1) Handle the command line, and/or interactive input of file names,
   --     and parse all of the source files.
   --     Recognize "-lang <language>" to switch language parser between
   --     the parsers included in Parsers array.
   --     If Strict_Ada_Parser is not zero, it is the index in Parsers of
   --     the parser for strict Ada, which must come after another parser
   --     for the same language.  It is used, in place of that one, for
   --     files with a suffix such as ".ads" or ".adb".
   --  2) If there were no errors, analyze all modules in the library.
   --     If "-command <op> <args>" was given, execute that command;
   --     otherwise prompt for commands and execute them.
   --     If "-run <args>" was given, execute the main procedure of the
   --     last ".adb" file named.  The same is done for "-command" if nothing
   --     follows it.  If there is no ".adb" file, "-run" means the same as
   --     "-command".
   --  3) Shut down the thread servers, and set the exit status.

   --  Exit status set by Parse_Analyze_And_Interpret_All.
   --  If there is more than one kind of error, the first that applies
   --  in the order Usage, Compile_Time, Usage (command), Run_Time is used.
   Exit_Success             : constant := 0;
   --  No errors.  If the program set its own exit status (e.g. via
   --  the "Set_Exit_Status" builtin), that status is left unchanged.
   Exit_Compile_Time_Errors : constant := 1;
   --  Syntax or semantic errors.
   --  This is also the status when an unhandled exception propagates
   --  out of the interpreter itself (an internal error).
   Exit_Usage_Errors        : constant := 2;
   --  Command-line errors: unknown flag, bad flag argument, input file
   --  that cannot be opened, or a "-command" whose operation is not found
   --  or is given the wrong number of arguments.
   Exit_Run_Time_Errors     : constant := 3;
   --  Errors while executing the program: a failed assertion or run-time
   --  check, an exception raised in execution, or termination by the user.

end PSC.Syntax;
