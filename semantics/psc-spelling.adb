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

package body PSC.Spelling is

   --------------
   -- Distance --
   --------------

   function Distance (Left, Right : String) return Natural is
      type Row is array (0 .. Right'Length) of Natural;
      Before_Last, Last, Cur : Row := (others => 0);

      function L (I : Positive) return Character is
        (Left (Left'First + I - 1));
      function R (J : Positive) return Character is
        (Right (Right'First + J - 1));
   begin
      for J in Row'Range loop
         Cur (J) := J;
      end loop;
      for I in 1 .. Left'Length loop
         Before_Last := Last;
         Last := Cur;
         Cur (0) := I;
         for J in 1 .. Right'Length loop
            Cur (J) := Natural'Min
              (Natural'Min (Cur (J - 1), Last (J)) + 1,
               Last (J - 1) + (if L (I) = R (J) then 0 else 1));
            if I > 1 and then J > 1 and then L (I) = R (J - 1)
              and then L (I - 1) = R (J)
            then
               Cur (J) := Natural'Min (Cur (J), Before_Last (J - 2) + 1);
            end if;
         end loop;
      end loop;
      return Cur (Right'Length);
   end Distance;

   --------------
   -- Is_Close --
   --------------

   function Is_Close (Left, Right : String) return Boolean is
      Shorter : constant Natural :=
        Natural'Min (Left'Length, Right'Length);
      Limit : constant Natural := (if Shorter >= 6 then 2 else 1);
   begin
      if Left = Right or else abs (Left'Length - Right'Length) > Limit then
         return False;
      elsif Shorter <= 2 then
         return Left'Length = 2 and then Right'Length = 2
           and then Left (Left'First) = Right (Right'Last)
           and then Left (Left'Last) = Right (Right'First);
      end if;
      return Distance (Left, Right) <= Limit;
   end Is_Close;

end PSC.Spelling;
