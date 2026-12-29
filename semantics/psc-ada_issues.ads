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

with PSC.Source_Positions;
package PSC.Ada_Issues is

   pragma Elaborate_Body;

   --  The Ada Issues (AIs) of the Ada Rapporteur Group for which the strict
   --  Ada front end has a feature, how far each of them is on its way to the
   --  standard, and the reports of their uses.
   --  See design/ada_issue_status_plan.md.
   --  To add an AI, add a line to the table in the body, run
   --  build/make_ada_issues.py, and call Log_Use where the feature is used.

   type AI_Status is
     (Proto,    --  The ARG has started to work on it
      ARG,      --  Approved by the ARG
      Ada2Y,    --  Approved by WG9, or in the draft of the next standard
      Ada22);   --  In Amendment 1 of Ada 2022

   procedure Log_Use (AI : String; Pos : Source_Positions.Source_Position);
   --  Report that the feature of the given AI, such as "AI22-0134-1", is used
   --  at Pos: nothing if its status is Ada22, an error if it is lower than
   --  what the user requires, else a warning, unless that is turned off.
   --  Uses in the units of the library are not reported.  By default, only
   --  the first use of each AI is.  An AI that is not in the table raises
   --  Program_Error.

   function Take_Errors return Natural;
   --  Return the number of errors reported since the last call

   function Is_Flag (Flag : String) return Boolean is
     (Flag in "-require-status" | "-allow-status" | "-ai-status");
   --  The flags that are followed by a value

   procedure Set_Flag (Flag, Value : String; Is_Valid : out Boolean);
   --  Handle one of these flags:
   --    -require-status LEVEL: an AI below this level gives an error.  The
   --      default is proto, which allows all of them.
   --    -allow-status LEVEL: no warnings for AIs that have at least this
   --      level.  The default is ada22.
   --    -ai-status AI=LEVEL: override the table, which can be out of date;
   --      also for tests.

   function Expected_Value (Flag : String) return String;
   --  Return what can follow the flag, for an error message

   Report_All_Uses : Boolean := False;
   --  Set by the flag "-all-ai-uses"

end PSC.Ada_Issues;
