--  Ada.Strings.Bounded.Equal_Case_Insensitive (RM A.4.10)

generic
   with package Bounded is new
     Ada.Strings.Bounded.Generic_Bounded_Length (<>);
function Ada.Strings.Bounded.Equal_Case_Insensitive
  (Left, Right : Bounded.Bounded_String) return Boolean
  with Nonblocking;
pragma Preelaborate (Ada.Strings.Bounded.Equal_Case_Insensitive);
