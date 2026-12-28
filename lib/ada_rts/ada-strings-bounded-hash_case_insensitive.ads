--  Ada.Strings.Bounded.Hash_Case_Insensitive (RM A.4.9)

with Ada.Containers;
generic
   with package Bounded is new
     Ada.Strings.Bounded.Generic_Bounded_Length (<>);
function Ada.Strings.Bounded.Hash_Case_Insensitive
  (Key : Bounded.Bounded_String) return Containers.Hash_Type
  with Nonblocking;
pragma Preelaborate (Ada.Strings.Bounded.Hash_Case_Insensitive);
