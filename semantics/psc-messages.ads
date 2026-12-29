------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2019, AdaCore                     --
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

with Ada.Containers.Vectors;
with PSC.Source_Positions;
with PSC.Strings;
package PSC.Messages is

   Number_Of_Errors : Natural := 0;

   Number_Of_Unrepaired_Errors : Natural := 0;
   --  Set by a parser that repairs syntax errors: the number of those
   --  in all files so far where the result should not be analyzed

   Is_Duplicate : Boolean := False;
   --  True if the latest message had been given already, and was left out

   Skip_Info : Boolean := False;
   --  If True, do not write out messages of kind "Info".  This is set when an
   --  error message needs no further explanation.

   Counting_Run_Time_Errors : Boolean := False;
   --  Set True just before the first command is executed.
   --  From then on, every message whose kind is not "Info" or "Warning"
   --  is counted in Number_Of_Run_Time_Errors.
   Number_Of_Run_Time_Errors : Natural := 0;

   procedure Put_Message
     (S : String;
      Src_Pos : Source_Positions.Source_Position;
      Message_Kind : String;
      Suppress_Duplicates : Boolean := True);
      --  Produce a message on the standard error output
      --  and in the error file.
      --  Suppress duplicate messages by default.

   procedure Put_Error
     (S : String;
      Src_Pos : Source_Positions.Source_Position;
      Message_Kind : String := "Error";
      Suppress_Duplicates : Boolean := True) renames Put_Message;
      --  Produce an error message on the standard error output
      --  and in the error file.
      --  Suppress duplicate messages by default.

   procedure Put_RT_Error
     (S : String;
      Src_Pos : Source_Positions.Source_Position;
      Message_Kind : String := "Runtime error";
      Suppress_Duplicates : Boolean := False) renames Put_Message;
      --  Produce an error message on the standard error output
      --  and in the error file.
      --  Do not suppress duplicate messages by default.

   procedure Put_Warning
     (S : String;
      Src_Pos : Source_Positions.Source_Position;
      Message_Kind : String := "Warning";
      Suppress_Duplicates : Boolean := True) renames Put_Message;
      --  Produce a warning message on the standard error output
      --  and in the error file.
      --  Suppress duplicate messages by default.

   procedure Parser_Error (S : String := "syntax error";
     Src_Pos : Source_Positions.Source_Position :=
       Source_Positions.Null_Source_Position);

   procedure Parser_Warning (S : String;
     Src_Pos : Source_Positions.Source_Position :=
       Source_Positions.Null_Source_Position);

   function Is_Error_File (Name : String) return Boolean;
      --  Return True if Name matches name of file where errors are logged.

   procedure Close_Error_File;
      --  Close error-messages file if it is open
      --  so it can be re-opened by a separate package or by compiled code.

   type Captured_Messages is private;
   --  Messages saved while capturing, to be written out later, or never

   procedure Begin_Capture;
      --  From now on, save messages instead of writing them out.
      --  Number_Of_Errors is still counted.  Used while parsing a file
      --  found by a directory search, whose errors matter only if
      --  one of its units turns out to be needed.

   Use_Of_AI : constant String := "Use of AI";
   --  The message kind by which PSC.Ada_Issues reports that the feature of an
   --  Ada Issue is used; the message is its name.  It is captured and dropped
   --  like any other message, but instead of being written out it is given to
   --  Report_Use_Of_AI, since only then is it known that the use matters.

   Report_Use_Of_AI : access procedure
     (AI : String; Pos : Source_Positions.Source_Position) := null;

   function Is_Capturing return Boolean;
   --  True between Begin_Capture and End_Capture

   procedure End_Capture (Saved : out Captured_Messages);
      --  Stop capturing, and return the messages saved since Begin_Capture

   procedure Begin_Trial (Outer : out Captured_Messages);
      --  Begin to capture messages that are thrown away by End_Trial.  This
      --  is allowed while capturing; Outer holds the state to be restored.
   procedure End_Trial (Outer : Captured_Messages);

   procedure Replay (Saved : Captured_Messages);
      --  Write out the given saved messages, as they would have been

   function Is_Empty (Saved : Captured_Messages) return Boolean;
      --  Return True if no messages were saved

private

   type Saved_Message is record
      S : Strings.U_String;
      Src_Pos : Source_Positions.Source_Position;
      Message_Kind : Strings.U_String;
      Suppress_Duplicates : Boolean;
   end record;

   package Saved_Message_Vectors is
     new Ada.Containers.Vectors (Positive, Saved_Message);

   type Captured_Messages is record
      Messages : Saved_Message_Vectors.Vector;
      Is_Nested : Boolean := False;  --  Was capturing when a trial began
   end record;

end PSC.Messages;
