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
with Ada.Strings.Maps;
with Ada.Strings.Unbounded;
with PSC.Spelling;

package body PSC.Ada_Aspects is

   use Ada.Strings.Unbounded;

   function U (S : String) return Unbounded_String
     renames To_Unbounded_String;

   Letters : constant String (1 .. 22) := "TASOCPUMEKXRZINBfVFQLc";
   --  A letter for each value of Entity_Kind, for use in the table

   type Aspect_Info is record
      Name        : Unbounded_String;
      Allowed     : Unbounded_String;
      --  The kinds of entity for which the RM permits it; "*" means that
      --  this is checked elsewhere
      Effective   : Unbounded_String;
      --  The kinds of entity for which it is implemented, or for which it is
      --  reported elsewhere
      Is_Boolean  : Boolean;
      Is_Harmless : Boolean;
      --  A correct program means the same if the aspect is ignored, or the
      --  RM permits to ignore it
      Is_Needed   : Boolean;
      --  A program cannot work without it
   end record;

   Table : constant array (Positive range <>) of Aspect_Info :=
     (
      (U ("Address"), U ("OUEKXRc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Aggregate"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Alignment"), U ("TSOCc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("All_Calls_Remote"), U ("UKIc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Allows_Exit"), U ("AUMENFc"), U ("UME"),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("Asynchronous"), U ("TUc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Atomic"), U ("TSOCfc"), U ("OC"),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Atomic_Components"), U ("TOfc"), U ("O"),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Attach_Handler"), U ("Mc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Bit_Order"), U ("Tc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Component_Size"), U ("TOc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Constant_Indexing"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Constrained"), U ("TSOCPV"), U ("TSOCPV"),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("Constructor_Extension"), U ("Tc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Convention"), U ("TASOCUMEfFc"), U ("T"),
       Is_Boolean => False, Is_Harmless => True, Is_Needed => False),
      (U ("CPU"), U ("UXRIc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Default_Component_Value"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Default_Initial_Condition"), U ("Tfc"), U ("Tf"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Default_Iterator"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Default_Storage_Pool"), U ("Ic"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Default_Value"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Discard_Names"), U ("TOUKZc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Dispatching"), U ("UKFc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Dispatching_Domain"), U ("Xc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Dynamic_Predicate"), U ("TSc"), U ("TSOCPUMEKXRZ"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Elaborate_Body"), U ("UKIc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Exclusive_Functions"), U ("Rc"), U (""),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("Export"), U ("TOUc"), U (""),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("External_Name"), U ("TOUc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("External_Tag"), U ("Tc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Full_Access_Only"), U ("TOCfc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Global"), U ("*"), U ("TASOCPUMEKXRZNB"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Implicit_Dereference"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Import"), U ("TOUc"), U (""),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => True),
      (U ("Independent"), U ("TOCfc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Independent_Components"), U ("TOfc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Inline"), U ("UMEIFc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Input"), U ("Tc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Integer_Literal"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Interrupt_Handler"), U ("Mc"), U (""),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("Interrupt_Priority"), U ("XRc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Iterator_Element"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Iterator_View"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Link_Name"), U ("TOUc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Machine_Radix"), U ("Tc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Max_Entry_Queue_Length"), U ("EXRc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("No_Controlled_Parts"), U ("Tfc"), U (""),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("No_Return"), U ("UMIFc"), U ("UMIFc"),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("Nonblocking"), U ("*"), U ("TASOCPUMEKXRZNBfF"),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("Object_Size"), U ("TSc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Output"), U ("Tc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Pack"), U ("Tc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Parallel_Calls"), U ("TUMKFc"), U ("TUM"),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("Parallel_Iterator"), U ("UMEFc"), U ("UME"),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("Post"), U ("AUMEFc"), U ("AUMEF"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Pre"), U ("AUMEFc"), U ("AUMEF"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Predicate_Failure"), U ("TSc"), U ("TSOCPUMEKXRZ"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Preelaborable_Initialization"), U ("TRfc"), U ("TRf"),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Preelaborate"), U ("UKIc"), U ("UKI"),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Priority"), U ("UXRc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Pure"), U ("UKIc"), U ("UKI"),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Put_Image"), U ("Tc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Read"), U ("Tc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Real_Literal"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Relative_Deadline"), U ("UXRc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Remote_Call_Interface"), U ("UKIc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Remote_Types"), U ("UKIc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Shared_Passive"), U ("UKIc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Size"), U ("TSOc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Small"), U ("Tc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Stable_Properties"), U ("TUXR"), U ("TU"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Static"), U ("Uc"), U ("U"),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("Static_Predicate"), U ("TSc"), U ("TSOCPUMEKXRZ"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Storage_Pool"), U ("TOc"), U (""),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Storage_Size"), U ("TAXc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => True, Is_Needed => False),
      (U ("Stream_Size"), U ("Tc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("String_Literal"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Synchronization"), U ("UMEc"), U ("UME"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Type_Invariant"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Unchecked_Union"), U ("Tc"), U (""),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False),
      (U ("Use_Formal"), U ("UKFc"), U ("UK"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Variable_Indexing"), U ("Tc"), U ("T"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Volatile"), U ("TSOCfc"), U ("O"),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Volatile_Components"), U ("TOfc"), U (""),
       Is_Boolean => True, Is_Harmless => True, Is_Needed => False),
      (U ("Write"), U ("Tc"), U ("Tc"),
       Is_Boolean => False, Is_Harmless => False, Is_Needed => False),
      (U ("Yield"), U ("UMEFc"), U (""),
       Is_Boolean => True, Is_Harmless => False, Is_Needed => False));

   function Lower (S : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Index_Of (Aspect : String) return Natural is
   --  Return 0 if there is no such aspect
   begin
      for I in Table'Range loop
         if Lower (To_String (Table (I).Name)) = Lower (Aspect) then
            return I;
         end if;
      end loop;
      return 0;
   end Index_Of;

   function Status_Of (Aspect : String; Kind : Entity_Kind) return Status is
      Where  : constant Natural := Index_Of (Aspect);
      Letter : constant String :=
        (1 => Letters (Entity_Kind'Pos (Kind) + 1));
   begin
      if Where = 0 then
         return Unknown;
      elsif Kind = A_Subprogram_Access_Type
        and then Index (Table (Where).Allowed, "A") = 0
      then
         return Status_Of (Aspect, A_Type);
      end if;
      declare
         Info : Aspect_Info renames Table (Where);
      begin
         return
           (if Index (Info.Effective, Letter) > 0 then Fine
            elsif Info.Allowed /= "*" and then Index (Info.Allowed, Letter) = 0
            then Not_Allowed
            elsif Info.Is_Harmless then Fine
            elsif Info.Is_Needed then Not_Supported
            else No_Effect);
      end;
   end Status_Of;

   function Is_Boolean (Aspect : String) return Boolean is
      Where : constant Natural := Index_Of (Aspect);
   begin
      return Where > 0 and then Table (Where).Is_Boolean;
   end Is_Boolean;

   function Image (Kind : Entity_Kind) return String is
     (case Kind is
         when A_Subprogram_Access_Type => "an access-to-subprogram type",
         when A_Clause => "an attribute definition clause",
         when others => Ada.Strings.Fixed.Translate
           (Lower (Kind'Image), Ada.Strings.Maps.To_Mapping ("_", " ")));

   function Hint (Aspect : String) return String is
   begin
      for Info of Table loop
         if Spelling.Is_Close
           (Lower (Aspect), Lower (To_String (Info.Name)))
         then
            return "; did you mean """ & To_String (Info.Name) & """?";
         end if;
      end loop;
      return "";
   end Hint;

end PSC.Ada_Aspects;
