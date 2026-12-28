--  Ada.Strings.Hash (RM A.4.9)

with Ada.Containers;
function Ada.Strings.Hash (Key : String) return Containers.Hash_Type
  with Nonblocking;
pragma Pure (Ada.Strings.Hash);
