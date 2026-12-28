--  Ada.Strings.Hash_Case_Insensitive (RM A.4.9)

with Ada.Containers;
function Ada.Strings.Hash_Case_Insensitive
  (Key : String) return Containers.Hash_Type
  with Nonblocking;
pragma Pure (Ada.Strings.Hash_Case_Insensitive);
