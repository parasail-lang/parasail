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

with Ada.Calendar;
with Ada.Exceptions;
with Ada.Text_IO.Text_Streams;
with PSC.Strings;
package PSC.Interpreter.Host_IO is
   --  Built-ins that give the body of Ada.Text_IO (lib/ada_rts) access to
   --  the Ada.Text_IO of the host.
   --
   --  A file is identified by a positive integer.  Rather than raise an
   --  exception, these return a status, which is one of the codes below.
   --  Those that return an integer return a negated error code, or a result
   --  that is not negative.  Those that return a string put the character
   --  with the code of the status in front of the result.
   --
   --  The codes must match those in lib/ada_rts/host_io.ads.
   pragma Elaborate_Body;

   type Status_Code is
     (OK, Status_Err, Mode_Err, Name_Err, Use_Err, Device_Err, End_Err,
      Data_Err, Layout_Err);

   function Status_Of (Excep : Ada.Exceptions.Exception_Occurrence)
     return Status_Code;
   --  Return the code for the exception, or raise it again if it is not one
   --  of those in Ada.IO_Exceptions

   procedure Set_Command (Words : Strings.U_String_Array);
   --  Make the first word the name of the program, and the others its
   --  arguments, for Ada.Command_Line.  If this is not called, the name and
   --  the arguments are those of the host, as is right for compiled code.

   function Text_Stream (Number : Word_Type)
     return Ada.Text_IO.Text_Streams.Stream_Access;
   --  Return a stream for the open file with the given number, or raise
   --  Status_Error

   function Text_Param (Params : Word_Ptr; Index : Offset_Within_Area)
     return String;
   --  Return the characters of the Univ_String parameter

   procedure Return_Text
     (Params : Word_Ptr; Text : String; Status : Status_Code := OK);
   --  Store a string result, with the status in front

   function To_Nanos (Date : Ada.Calendar.Time) return Word_Type;
   --  Return the nanoseconds since the start of 2150 in UTC, which is how
   --  Ada.Calendar represents a time in lib/ada_rts

   procedure Return_Error (Params : Word_Ptr; Status : Status_Code);
   --  Store the negated error code as an integer result

end PSC.Interpreter.Host_IO;
