--  Ada.Strings.Unbounded.Hash (RM A.4.9)

with Ada.Containers;
function Ada.Strings.Unbounded.Hash
  (Key : Unbounded_String) return Containers.Hash_Type
  with Nonblocking;
pragma Preelaborate (Ada.Strings.Unbounded.Hash);
