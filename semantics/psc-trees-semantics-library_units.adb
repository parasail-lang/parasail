------------------------------------------------------------------------------
--                              P A R A S A I L                             --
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
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

with Ada.Containers.Vectors;

package body PSC.Trees.Semantics.Library_Units is

   type Unit_Info is record
      Unit : Optional_Tree;
      Is_Interface_Like : Boolean := False;
      Origin : Unit_Origin := Explicit_File;
      Needed : Boolean := False;
      Taken : Boolean := False;
   end record;

   package Unit_Vectors is new Ada.Containers.Vectors (Positive, Unit_Info);

   Units : Unit_Vectors.Vector;

   Current_Origin : Unit_Origin := Explicit_File;

   ----------------
   -- Set_Origin --
   ----------------

   procedure Set_Origin (Origin : Unit_Origin) is
   begin
      Current_Origin := Origin;
   end Set_Origin;

   --------------
   -- Add_Unit --
   --------------

   procedure Add_Unit (Unit : Optional_Tree; Is_Interface_Like : Boolean) is
   begin
      Units.Append
        ((Unit => Unit,
          Is_Interface_Like => Is_Interface_Like,
          Origin => Current_Origin,
          Needed => Current_Origin = Explicit_File,
          Taken => False));
   end Add_Unit;

   -----------------------
   -- Take_Needed_Units --
   -----------------------

   procedure Take_Needed_Units (Interfaces, Bodies : in out Lists.List) is
   begin
      for Info of Units loop
         if Info.Needed and then not Info.Taken then
            if Info.Is_Interface_Like then
               Lists.Append (Interfaces, Info.Unit);
            else
               Lists.Append (Bodies, Info.Unit);
            end if;
            Info.Taken := True;
         end if;
      end loop;
   end Take_Needed_Units;

end PSC.Trees.Semantics.Library_Units;
