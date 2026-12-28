--  Ada.Strings.Unbounded.Hash_Case_Insensitive (RM A.4.9)

with Ada.Containers;
function Ada.Strings.Unbounded.Hash_Case_Insensitive
  (Key : Unbounded_String) return Containers.Hash_Type
  with Nonblocking;
pragma Preelaborate (Ada.Strings.Unbounded.Hash_Case_Insensitive);
