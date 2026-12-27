------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2026, AdaCore                     --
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

with Ada.Containers.Indefinite_Hashed_Maps;
with PSC.Strings;
package body PSC.Literal_Texts is

   use Source_Positions;

   function Is_Same_Place (Left, Right : Source_Position) return Boolean is
     (Strings."=" (Left.File, Right.File) and then Left.Line = Right.Line
      and then Left.Col = Right.Col);

   function Hash (Pos : Source_Position) return Ada.Containers.Hash_Type is
     (Ada.Containers.Hash_Type'Mod (Source_Positions.Hash (Pos)));

   package Text_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (Key_Type => Source_Position, Element_Type => String,
      Hash => Hash, Equivalent_Keys => Is_Same_Place);
   --  An element is the changed text, a blank, and the original text

   Texts : Text_Maps.Map;

   procedure Note_Text
     (Pos : Source_Position; Changed, Original : String) is
   begin
      if Changed /= Original then
         Texts.Include (Pos, Changed & ' ' & Original);
      end if;
   end Note_Text;

   function Original_Text
     (Pos : Source_Position; Str : String) return String is
      Place : constant Text_Maps.Cursor := Texts.Find (Pos);
   begin
      if Text_Maps.Has_Element (Place) then
         declare
            Text : constant String := Text_Maps.Element (Place);
         begin
            if Text'Length > Str'Length + 1
              and then Text (Text'First .. Text'First + Str'Length) =
                Str & ' '
            then
               return Text (Text'First + Str'Length + 1 .. Text'Last);
            end if;
         end;
      end if;
      return Str;
   end Original_Text;

end PSC.Literal_Texts;
