with Ada.Characters.Handling; use Ada.Characters.Handling;
separate (Main_Unit)
package body Q is
   function F return Integer is (X + 1);
   procedure G is separate;
end Q;
