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

with Ada.Characters.Handling;
with Ada.Strings.Fixed;
with PSC.Messages;
with PSC.Strings;
package body PSC.Ada_Issues is

   use Ada.Characters.Handling;

   type AI_Info is record
      AI      : Strings.U_String;
      Status  : AI_Status;
      Feature : Strings.U_String;   --  As the subject of a message
   end record;

   function U (S : String) return Strings.U_String is
     (Strings.String_Lookup (S));

   --  build/make_ada_issues.py updates the status, the title in the comment,
   --  and the date.  The rest of a line is written by hand.

   --  Last refresh: 2026-12-29
   Table : array (Positive range <>) of AI_Info :=
     (
      --  Attributes in the expression of Default_Value
      (U ("AI22-0036-1"), Ada2Y,
       U ("an attribute of the type itself in its Default_Value")),
      --  Parallel_Calls aspect for types
      (U ("AI22-0059-1"), Ada2Y,
       U ("the aspect Parallel_Calls of a type")),
      --  No_Return for access-to-subprogram types and formal subprograms
      (U ("AI22-0090-1"), Ada2Y,
       U ("the aspect No_Return of a formal subprogram")),
      --  Generalize prefixed views
      (U ("AI22-0091-1"), Ada2Y,
       U ("a prefixed call for an untagged type")),
      --  Allow Both Add_Named and Add_Unnamed in Aggregate aspect
      (U ("AI22-0134-1"), Ada2Y,
       U ("having both Add_Named and Add_Unnamed")),
      --  Allow Indexing Aspects on Untagged Types
      (U ("AI22-0136-1"), Ada2Y,
       U ("an indexing aspect of an untagged type")),
      --  Easing the use of Unconstrained Objects
      (U ("AI22-0148-3"), ARG,
       U ("an unconstrained object, or the aspect Constrained,"))
     );
   --  End of the table

   Is_Reported : array (Table'Range) of Boolean := (others => False);

   Required : AI_Status := Proto;
   Allowed  : AI_Status := Ada22;

   Is_Off_Switch_Shown : Boolean := False;
   --  Whether the user has been told how to turn off the warnings

   Num_Errors : Natural := 0;

   function Image (Status : AI_Status) return String is
     (case Status is
         when Proto => "Proto",
         when ARG   => "ARG",
         when Ada2Y => "Ada2Y",
         when Ada22 => "Ada22");

   function Index_Of (AI : String) return Natural is
   --  Return the index of AI in Table, or 0
   begin
      for I in Table'Range loop
         if Strings.To_String (Table (I).AI) = To_Upper (AI) then
            return I;
         end if;
      end loop;
      return 0;
   end Index_Of;

   procedure Report_Use
     (AI : String; Pos : Source_Positions.Source_Position) is
   --  Called by PSC.Messages when it is certain that the use matters
      Where : constant Positive := Index_Of (AI);
      Info  : AI_Info renames Table (Where);
      Name  : constant String := Strings.To_String (Info.Feature);
      Is_Error : constant Boolean := Info.Status < Required;
   begin
      if (Is_Reported (Where) and then not Report_All_Uses)
        or else (not Is_Error and then Info.Status >= Allowed)
      then
         return;
      end if;
      Is_Reported (Where) := True;
      Messages.Skip_Info := False;
      if Is_Error then
         Messages.Put_Error
           (Name & " (" & AI & ") has status " & Image (Info.Status)
              & ", but " & Image (Required) & " is required", Pos);
         if not Messages.Is_Duplicate then
            Num_Errors := Num_Errors + 1;
         end if;
      else
         Messages.Put_Warning
           (Name & " is not yet standard Ada (" & AI & ", status "
              & Image (Info.Status) & ")", Pos);
         if not Is_Off_Switch_Shown then
            Is_Off_Switch_Shown := True;
            Messages.Put_Message
              ("the flag -allow-status " & To_Lower (Image (Info.Status))
                 & " turns off the warnings for features that have at least "
                 & "this status",
               Src_Pos => Pos, Message_Kind => "Info");
         end if;
      end if;
   end Report_Use;

   procedure Log_Use (AI : String; Pos : Source_Positions.Source_Position) is
      Where : constant Natural := Index_Of (AI);
   begin
      if Where = 0 then
         raise Program_Error with AI & " is not in PSC.Ada_Issues";
      elsif Table (Where).Status < Ada22
        and then Ada.Strings.Fixed.Index
          (Strings.To_String (Strings.To_U_String (Pos.File)), "/ada_rts/") = 0
      then
         Messages.Put_Message
           (Strings.To_String (Table (Where).AI), Pos,
            Message_Kind => Messages.Use_Of_AI);
      end if;
   end Log_Use;

   function Take_Errors return Natural is
      Result : constant Natural := Num_Errors;
   begin
      Num_Errors := 0;
      return Result;
   end Take_Errors;

   procedure Set_Level
     (Name : String; Level : in out AI_Status; Is_Valid : out Boolean) is
   begin
      Is_Valid := False;
      for L in AI_Status loop
         if To_Lower (Name) = To_Lower (Image (L)) then
            Level := L;
            Is_Valid := True;
         end if;
      end loop;
   end Set_Level;

   procedure Set_Flag (Flag, Value : String; Is_Valid : out Boolean) is
      Equals : constant Natural := Ada.Strings.Fixed.Index (Value, "=");
      Where  : Natural;
   begin
      if Flag = "-require-status" then
         Set_Level (Value, Required, Is_Valid);
      elsif Flag = "-allow-status" then
         Set_Level (Value, Allowed, Is_Valid);
      else
         Where := (if Equals = 0 then 0
                   else Index_Of (Value (Value'First .. Equals - 1)));
         Is_Valid := Where > 0;
         if Is_Valid then
            Set_Level (Value (Equals + 1 .. Value'Last), Table (Where).Status,
                       Is_Valid);
         end if;
      end if;
   end Set_Flag;

   function Expected_Value (Flag : String) return String is
     (if Flag = "-ai-status"
      then "AI=LEVEL, where AI is an Ada Issue with an implemented feature, "
        & "and LEVEL is proto, arg, ada2y or ada22"
      else "proto, arg, ada2y or ada22");

begin
   Messages.Report_Use_Of_AI := Report_Use'Access;
end PSC.Ada_Issues;
